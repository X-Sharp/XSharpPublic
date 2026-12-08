# Bench Hygiene: Isolated Memory Measurement, Insert-Undo Chain, Review Minors (OI-097, OI-114, OI-115)

| | |
|---|---|
| **Status** | Design approved in conversation (2026-10-23), spec awaiting review |
| **Date** | 2026-10-23 |
| **Basis** | Perf-step report `2026-10-22-parser-phase1-perf-step-report.md` §8; open items OI-097, OI-114, OI-115 (`docs/superpowers/open-items.md`) |
| **Open items taken** | OI-097, OI-114, OI-115 (OI-112 stays open) |
| **Branch** | local `feature/parser-phase1-diff` (head `5f3742a8ac`, not pushed) |
| **Kind** | Bench and test change, one plan |

## 1. Goal

The bench and its tests must be reliable before the Phase 1 IDE integration:

- the full test suite runs green repeatedly, without the negative `memoryPerKLineKB.newParser` of OI-097 (2 of 6
  full-suite runs failed after the editor-pattern change);
- the chained (editor-pattern) keystroke field describes an editor in all its fields: the chained text no longer collects
  syntax errors (OI-114), so its `withDiagnostics`, `diagnosticsOnly` and `gcEditsInDiagnostics` become usable;
- the deferred minors of the editor-pattern review are settled (OI-115).

The parser does not change (no file under `XSharpCodeAnalysis`). The fixed keystroke field (`keystrokeNet48.newParser`)
and the Gate 0 field keep their definition. `memoryPerKLineKB.newParser` keeps its meaning (retained bytes of the trees
of all corpus files, per 1,000 lines); only the process it is measured in changes.

### Out of scope

- OI-112 (affinity guard fixes, the `exitedBeforePin` gap of `processCheck`, its missing tests and doc fixes).
- The net9 incremental measurements and the old editor path.
- Any parser change.

## 2. Design

### 2.1 OI-097: prove the cause, then measure the retained memory in a fresh process

**Hypothesis.** `Measurements.Run` measures `memoryPerKLineKB.newParser` in its own process
(`RetainedBytesNewParser`: `GC.GetTotalMemory(true)` before and after parsing the corpus while holding the trees). In the
test host that process has run thousands of tests before; memory that the earlier tests left behind (pooled buffers that a
gen2 collection trims after some idle time, expiring caches) can be freed inside the measurement window, so `after - before`
comes out smaller than the trees, even negative. Alone the test always passes.

**Diagnosis (throwaway, not committed).** `RetainedBytesNewParser` gets temporary logging to stderr: `before`, `after`, and
`afterDrop` (a third `GC.GetTotalMemory(true)` after the trees are released), plus `GC.GetGCMemoryInfo()` heap size and
generation sizes at each point. The full suite runs until two negative values have been seen, at most eight runs.

- A negative run whose `afterDrop` is more than 1 MiB below `before` (memory not owned by the trees was freed inside the
  window) confirms the hypothesis.
- If no run goes negative in eight runs, the result is recorded as inconclusive and the fix goes ahead: isolation removes
  the dependency on the process history whatever its form.
- If a negative run shows `afterDrop` within 1 MiB of `before` (nothing else was freed, yet the trees measure negative),
  the hypothesis is wrong: the executor stops and asks the user.

The logging is removed before the fix is committed; its output is kept as evidence (user paths scrubbed).

**Fix.** The bench gets a hidden mode `--retained-memory <corpus-list>` (one absolute `.prg` path per line):

- it opts its process out of EcoQoS as the bench does at start, loads every file with `BenchCorpus.OptionsFor`, runs
  `RetainedBytesNewParser` unchanged (warm-up pass, `before`, parse while holding, `after`) and prints one JSON line
  `{"retainedBytes": n, "process": {...}}`, where `process` has the shape the X# children report (`affinityMask`,
  `ecoQosOptedOut`, as read by `ReportedByChild`);
- `Measurements.Run` writes the list into its work folder, starts the mode as a child process and reads `retainedBytes`.
  The child is pinned like the baseline children (`ProcessQos.PinLikeCurrent`), registered with the affinity guard and
  recorded in `processes` with `"command": "retained-memory"`; `processCheck` covers it.
- How the child is started: the bench's apphost `XSharp.Syntax.Bench.exe` next to the bench assembly when it exists,
  otherwise `dotnet <XSharp.Syntax.Bench.dll>`; the path comes from the bench assembly's location, so the same code works
  from the bench and from the test host. The child start reuses the code of `RunBaseline` (one helper that takes the file
  name, the arguments and the command label; `RunBaseline` calls it with the baseline exe and its `DEVPATH`).
- The methodology note of `memoryPerKLineKB` says "measured in a fresh bench process (`--retained-memory`)".

### 2.2 OI-114: insert-undo chain

With `chain`, the X# child `newkeystroke` performs per edit of the list (warm-up and timed alike, in list order):

1. the insert, timed and recorded exactly as today (`WithChangedText` timed, then `GetParseDiagnostics` timed, collection
   counts before, between and after);
2. its undo, untimed and without a row: the new text is `text.WithChanges(delete of the inserted length at the position)`,
   the new tree `WithChangedText` of the insert's tree, then `GetParseDiagnostics` of that tree (an editor asks for the
   diagnostics after every keystroke).

Text and tree chain through both steps: `texts[doc]` and `trees[doc]` are the undo's text and tree after each edit. After
every undo the text has the original content again, so every timed insert has the position and text of the same edit in
the fixed pattern; only the tree it starts from differs (the chain of the earlier edits instead of the original tree).
Clamping and the CR/LF rule stay as guards; with the undo they never move a position.

- The chained JSON gets `"chainEdit": "insert-undo"` after `"pattern"`, so these JSONs are told apart from the
  accumulating chain of report §8.
- The chained JSON gets `"chainRestored": true|false`: after the last edit, the text of every document equals its original
  text (a full string comparison, outside any timed part).
- `keystroke-new-chained.csv` keeps its columns and has one row per timed insert, as today.

### 2.3 OI-115: review minors

- **Deterministic breakdown test (review Focus 4).** The X# child gets a command `breakdown <csv>`: it reads a
  `keystroke-new.csv` (with the `gen0d;gen1d;gen2d` columns) into rows and prints `{` + `Breakdown(rows)` + `}`. A test
  writes a constructed CSV and asserts exact counts, including one edit with collections in both calls (counts once in
  `gcEdits.any` and once in each of `gcEditsInReparse.any` and `gcEditsInDiagnostics.any`), an edit with a collection only
  in the diagnostics (counts in `withoutGcInReparse`), an edit without any collection, and the generation fields.
- **Distinct process names.** The chained child is recorded in `processes` as `"newkeystroke chain"`, the fixed one stays
  `"newkeystroke"`.
- **Docstring.** `KeystrokeChained_PositionBeyondText_IsClamped` says the clamping is defensive (the bench's lists never
  reach it), not that the texts grow and shrink.
- **Report §8** gets its two over-long lines wrapped.
- **Dropped: a dedicated test of the tree chaining.** A tree that is not chained gives the same results through the text's
  change chain and differs only in time; no assertion on the child's output can tell the two apart. OI-115 records this
  item as dropped with that reason.

### 2.4 Tests

- `Measurements_ProduceAllFields`: keeps `memoryPerKLineKB.newParser > 0`; `processes` has an entry with command
  `retained-memory` that passed the pin (or `exitedBeforePin`), and `processCheck` is `ok`.
- A test of the hidden mode: `--retained-memory` over a two-file list returns `retainedBytes > 0` and a `process` object.
- `KeystrokeOnly_WritesBreakdown`: the chained JSON has `chainEdit` `insert-undo` and `chainRestored` true; the
  `processes` commands contain `newkeystroke` and `newkeystroke chain`.
- A child-level test: for one edit list, every position of `keystroke-new-chained.csv` equals the position of the same
  row of `keystroke-new.csv` (same list run fixed and chained through `RunNewKeystrokeChild`).
- The breakdown test of §2.3.
- The existing clamping and CR/LF tests stay green (their edit lists still exercise the guards: their positions are
  constructed to reach them).

## 3. Validation and report

- **OI-097:** after the fix, five consecutive full-suite runs green. Together with the diagnosis this closes OI-097.
- **OI-114:** Release build, pinned runs on the head (`--keystroke-only --affinity FFFF --seed 4711`, 1,000 and 5,000 edits
  per document, two runs each, through the pinning launcher), `processCheck` ok, `chainRestored` true.
- **Report §9** in the perf-step report: the insert-undo chain against the fixed pattern for concat-vo and concat-core (the
  §8 tables: p95, p95 without GC edits, p95 without a collection in the reparse, collections per call, p95 with
  diagnostics, gen0/gen1/gen2 in the reparse), whether `GetParseDiagnostics` still grows (median per fifth), and the
  OI-097 diagnosis with its evidence. §8 stays as the record of the accumulating chain.
- Evidence under `docs/superpowers/specs/phase1-evidence/perf/insert-undo/` (JSONs, gzipped CSVs, analysis outputs, the
  OI-097 diagnosis log; user paths scrubbed to `<user>`).
- `open-items.md`: OI-097, OI-114 and OI-115 done with their commits (OI-115's tree-chaining item dropped with the reason).

## 4. Risks

- **The child start differs between the bench and the test host.** If the test output folder has neither a usable apphost
  nor a runtimeconfig for `dotnet <dll>`, the child cannot start there; the plan verifies the test output folder before
  relying on it.
- **The fresh process measures a different number.** A heap without history can give a somewhat different
  `memoryPerKLineKB.newParser` than the in-process value of earlier runs (Phase 0: 665.5 KB/KLine). The report notes the
  first value of the new procedure next to the earlier one; the meaning does not change.
- **The undo adds untimed work between the timed inserts** (a reparse and a diagnostics call per edit), which allocates and
  can move collections into the untimed part. That is what an editor does too; the fixed pattern stays the comparison
  basis.
- **The diagnosis may not reproduce the failure** in eight runs; the fix proceeds (see §2.1) and the report says the cause
  stayed unconfirmed.

# Phase 1 Perf Step (D4) Report

| | |
|---|---|
| **Spec** | `2026-10-22-parser-phase1-perf-step-design.md` (decisions P1 (a), P2, P3) |
| **Plan** | `../plans/2026-10-22-parser-phase1-perf-step.md` (rulings R-1 to R-4) |
| **Branch** | local `feature/parser-phase1-diff`; Task 3 measured on `3dd0ca81cf` |
| **Evidence** | `phase1-evidence/perf/` (`aa/`, `history/`, `breakdown.tsv`, `runs.txt`, `keystroke-breakdown.py`; §7 `gen0-spike/`, §8 `editor-pattern/`, §9 `insert-undo/`, §10 `oi116-probe/`) |
| **Open items** | OI-020 to OI-026; new OI-110, OI-111; §7 OI-113; §8 OI-114, OI-115; §9 OI-116; §10 answers OI-116's probe |

## 1. Noise floor and breakdown (Task 3)

### 1.1 Procedure

Release builds; every run `XSharp.Syntax.Bench.exe --keystroke-only --seed 4711` (new parser only, Task 2b), started
through a launcher that pins the bench to 0xFFFF; the bench pins and opts out its `XsParserBaseline` child (Task 1). All
26 runs: exit 0, `processCheck` `ok`. They ran with the Task 2b guard, which could not see a drift (§2), so its
`affinityRepins` 0 proves nothing; what protects these runs is their length: each takes seconds, below the 3.5–7.5
minutes after which the machine was seen to reset a pin.

- **A/A**: four runs with 1,000 timed edits per document and four with 5,000 (P3), alternating, on `3dd0ca81cf`.
- **History points** (R-3): `XSharp.CodeAnalysis.dll` (netstandard2.0, Release) of W3 final `e8571f523a`, W4 final
  `1c5537b0c4` and the head, built in temporary worktrees (removed and pruned afterwards; they needed the bootstrap
  `csc` of the main checkout, `src/Roslyn` is unchanged between the three), measured by the same bench with
  `--code-analysis`, interleaved W3, W4, head: four rounds at 1,000 edits, two at 5,000.
- `keystroke-breakdown.py` reads the per-edit CSVs (kept as `*.keystroke-new.csv.gz`) and writes `breakdown.tsv`.

### 1.2 Numbers (net48, per document, ms; min / median / max over the runs)

A **GC edit** is an edit during whose two timed calls (`WithChangedText`, then `GetParseDiagnostics`) at least one
collection ran: the child reads the collection counts before the first call and after the second (`Baseline.prg`
`Keystroke.RunNew`), while the p95 columns without "diagnostics" time `WithChangedText` alone. A collection that ran
inside `GetParseDiagnostics` therefore flags an edit whose `WithChangedText` time it did not touch (OI-111).

| Runs | Document | p95 `WithChangedText` | p95 with diagnostics | p95 without GC edits | GC edits | median `WithChangedText` of a GC edit, by highest generation: gen0 / gen1 / gen2 | p95 edit is a GC edit |
|---|---|---|---|---|---:|---|---:|
| A/A 1k | concat-vo | 3.19 / 3.57 / 3.94 | 3.61 / 3.88 / 4.03 | 0.70 / 0.71 / 0.75 | 5.1% | 4.3 / 20.5 / 61.6 | 4 of 4 |
| A/A 5k | concat-vo | 2.99 / 3.21 / 3.50 | 3.45 / 3.69 / 3.95 | 0.70 / 0.71 / 0.71 | 5.0% | 4.0 / 18.1 / 66.0 | 4 of 4 |
| A/A 1k | concat-core | 1.87 / 1.97 / 2.11 | 2.13 / 2.23 / 2.47 | 0.70 / 0.76 / 0.80 | 4.5% | 3.1 / 9.3 / 11.2 | 0 of 4 |
| W3 1k | concat-vo | 0.93 / 1.67 / 1.84 | 3.80 / 5.28 / 5.68 | 0.66 / 0.70 / 0.72 | 7.2% | 2.0 / 10.6 / 3.1 | 3 of 4 |
| W4 1k | concat-vo | 1.07 / 3.24 / 3.85 | 2.81 / 3.70 / 4.21 | 0.68 / 0.72 / 0.78 | 4.5% | 4.8 / 36.2 / 66.4 | 2 of 4 |
| head 1k | concat-vo | 3.10 / 3.38 / 3.86 | 3.63 / 3.81 / 4.07 | 0.70 / 0.72 / 0.76 | 5.0% | 4.5 / 20.4 / 68.2 | 4 of 4 |
| W3 5k | concat-vo | 0.92 / 1.55 / 2.19 | 4.49 / 5.58 / 6.66 | 0.66 / 0.68 / 0.69 | 7.1% | 1.1 / 11.8 / 29.9 | 1 of 2 |
| W4 5k | concat-vo | 3.08 / 3.24 / 3.40 | 3.38 / 3.46 / 3.54 | 0.69 / 0.70 / 0.71 | 4.7% | 4.4 / 17.1 / 68.1 | 2 of 2 |
| head 5k | concat-vo | 3.18 / 3.29 / 3.40 | 3.38 / 3.62 / 3.85 | 0.70 / 0.70 / 0.70 | 4.9% | 4.2 / 17.6 / 69.6 | 2 of 2 |

The gen columns are medians of per-run medians over few edits (9–38 per run and generation) and mix GC edits whose
collection ran in `WithChangedText` with ones whose collection ran in `GetParseDiagnostics`; §1.3 separates the two.

The p95 of the `IncrementalMember` edits without a GC equals the p95 without GC edits within 0.03 ms in every concat-vo
run (`p95Member` in `breakdown.tsv`): the other outcomes (16–17% of the edits; in `aa-1k-1` Incremental 76,
IncrementalMemberRange 49, IncrementalRange 22, PreprocessorTrivia 16, NoContainingEntity 1) are not slower. The aggregate net48 p95 with diagnostics (both documents, the Gate 0 field) is 2.79 / 2.84 / 2.88 in the A/A
1k runs (W3 3.26, W4 2.35, head 2.72 median); these `--keystroke-only` runs are not comparable one to one with the
`--all` runs of W5 §10 (2.215), where the child runs after the other measurements.

### 1.3 Explanation (OI-020, OI-021)

- **concat-vo: the per-document p95 is decided by the edits that take a collection inside `WithChangedText`.** About 5%
  of the concat-vo edits are GC edits (gen0 always; more than half of them also gen1, a fifth to a quarter gen2), and
  the p95 is rank 950 of 1,000 (the 51st slowest): it lands at the edge of that group. The p95 edit is a GC edit in 22 of
  26 concat-vo runs. In the A/A, W4 and head runs the sorted times jump around ranks 940–960 from about 1 ms to 3–6 ms,
  so a few such edits more or fewer move the p95 by milliseconds with the same code: W4's runs give 1.07 and 3.85 ms;
  the head's A/A spread is 0.75 ms (1k) and 0.51 ms (5k).
- **concat-core is different:** its p95 edit is a GC edit in 3 of 26 runs; the p95 (1.5–2.2 ms) is set by the slowest
  `IncrementalMember` edits without a GC, just above the 4.5% GC edits.
- **The reparse itself did not get slower.** Without the GC edits the concat-vo p95 is 0.66–0.78 ms for W3, W4 and the
  head alike (concat-core 0.67–1.25 ms).
- **Collections inside the reparse: same share, costlier gen0 since W4.** Counting a GC edit as "in the reparse" when its
  `WithChangedText` took at least 1 ms (a proxy, OI-111), pooled over all concat-vo edits per build:

  | Build | GC edits | in the reparse | gen0-only in the reparse: share, median ms | gen1 / gen2 in the reparse, median ms | GC edits with reparse 1–3 ms | edits with reparse ≥ 3 ms |
  |---|---:|---:|---|---|---:|---:|
  | W3 | 7.1% | 4.36% | 1.77%, 2.75 | 31–35 / 63–68 | 1.20% | 3.84% |
  | W4 | 4.6% | 4.52% | 1.80%, 4.50 | 17–37 / 64–68 | 0.14% | 5.16% |
  | head (incl. A/A) | 4.9% | 4.66% | 1.83%, 4.43 | 18–21 / 64–69 | 0.22% | 5.26% |

  The share of edits that take a collection inside the reparse did not change (4.4–4.7%), nor did the gen2 cost
  (63–69 ms). The gen1 cost got cheaper rather than costlier (pooled median W3 32 ms, W4 19 ms, head 19 ms; W4's 1k
  runs give 37 ms). W3's additional GC edits (39% of its GC edits)
  had their collection inside `GetParseDiagnostics`, which spent much more time in W3 (median of the run means 0.31–0.35
  ms per edit without a GC, against 0.02–0.04 ms from W4 on); they do not reach the p95 of `WithChangedText`.
- **What changed at W4 is the cost of a gen0 collection inside the reparse:** median 2.75 ms in W3, about 4.5 ms from W4
  on. In W3, 58% of these edits (1.02% of all edits) took 1–3 ms and 42% (0.75%) already 3 ms or more; in W4, 94% of
  them (1.70% of all edits) take 3 ms or more. The share of edits whose reparse takes 3 ms or more rose from 3.84% to
  5.16% (+1.32 points: gen0 +0.95, gen2 +0.26, edits without GC +0.10, gen1 +0.01) and crossed the 5% of the p95 rank: the p95 moved from just
  below that group into it. This threshold effect is the 1.16 → 2.82 ms step of W4 §10, and it is reproducible (5k: W3
  0.92–2.19 ms, W4 3.08–3.40 ms, A/A spread 0.51 ms). A gen0 collection costs more when more of the young objects
  survive it; a reparse that builds more nodes (statements became full nodes in W4) would explain that, but it is not
  measured here (OI-110). With diagnostics the edits got cheaper: concat-vo p95 with diagnostics W3 5.28 → W4 3.70 →
  head 3.81 ms (median), the aggregate Gate 0 field W3 3.26 → head 2.72 ms.
- **Verdict (spec §4): row 3 ("both").** The per-document p95 sits on the knee of the GC edits (row 1), and the raw
  p95 does step between W3 and W4, reproducibly and caused by W4 code (row 2): mainly the ~1.7 ms higher cost of the gen0
  collections that land in the reparse (1.8% of the edits), which pushes them across the p95 rank. The reparse without a
  collection is unchanged and the total of reparse plus diagnostics improved. OI-020 and OI-021 are explained. The
  controller first classified this as row 1 and continued (R-4 checkpoint message, 2026-10-22); the final review
  reclassified it as row 3, which spec §4 hands to the user: the recommended scope is to defer the gen0 cost to OI-110
  (IDE integration, real editor with background GC). **User decision (2026-10-23): investigate the gen0 cost now, before the IDE integration** (a spike on surviving nodes since W4; OI-110 target changed).
- **Recommended per-document numbers from now on:** next to the overall p95, the p95 without GC edits, the GC edit share
  and, once the child counts collections per call (OI-111), the share of edits with a collection inside the reparse. The
  overall per-document p95 stays reported but is not a basis for a before/after verdict on its own.
- **What remains real** is the size of a collection pause on a 10,000-line document in the net48 child: gen2 about
  63–69 ms in every build since W3, gen1 about 19 ms (W3 32 ms), gen0 about 4.5 ms since W4; together they hit about 5%
  of the edits. Whether the editor sees it (VS
  runs a background GC on a much larger heap) belongs to the IDE integration (OI-110).

## 2. Bench hygiene (OI-026; Tasks 1, 2b, 2c)

- **Task 1** (`71a7815a27`, `a0a5955836`): the bench opts itself out of EcoQoS (module initializer), gives every
  `XsParserBaseline` child its own affinity mask and the opt-out right after the start (`ProcessQos.PinLikeCurrent`), the
  child opts itself out in `Start`, and every run records `machine.process`, `processes[]` and `processCheck`.
- **Task 2b** (`3dd0ca81cf`), added by a controller ruling: a probe showed that on this machine something resets the
  affinity of CPU-busy processes from 0xFFFF to 0xFFFFF after 3.5–7.5 minutes (an idle process kept its pin for 8
  minutes); a pin at start is not enough for the 35-minute `--all` runs. `AffinityGuard` re-pins the bench and its
  children every 500 ms; `--keystroke-only` runs only the new parser's child command (seconds instead of ten minutes).
- **Task 2c** (`11f5c3d119`), added after the first closing A/B (§3.3): `Process.ProcessorAffinity` is cached per
  `Process` object until `Refresh()`, so the Task 2b guard never saw a drift made by someone else (its test simulated the
  drift through the same object). The guard now refreshes before each check, every read in `ProcessQos` is fresh, the
  guard test drifts through a separate `Process` object (RED on the old code), and `--affinity <hex>` pins the bench in
  `Main` and sets the guard mask (no race with the launcher's pin).
- Result: in the closing A/B every run has `processCheck` `ok`; the guard corrected 11–13 drifts per `--all` run (7–8 of
  them on the bench itself). Task 3's runs took seconds each and were not affected; W5's and earlier long runs may have
  drifted mid-run.

## 3. Code items (OI-022 to OI-025)

Micro-benchmarks: `XSharp.Syntax.Bench --micro <glob>` (BenchmarkDotNet, `[MemoryDiagnoser]`, texts built in
`[GlobalSetup]`), four interleaved pairs per item, judged on the median of the means plus Allocated (controller
amendment of R-1: the two-pair rule flipped on one outlier run of a bimodal benchmark; ratified by the user 2026-10-23).
Evidence: `perf/micro/<item>/`. The micro runs were pinned by the launcher only: `--micro` (like `--antlr-only`) runs
without the affinity guard and records no process state, and all of them ran before Task 2c. The OI-022 bimodality may
partly be drift. The verdicts do not depend on the timings: the kept items are deterministic allocation reductions or
answer-equal simplifications (OI-112 adds the guard to `--micro`).

### 3.1 Results

| Item | Change | Benchmark | Mean, median of 4 (before → after) | Allocated | Verdict |
|---|---|---|---|---|---|
| OI-022 | `XsTokenAdapter.LexFile`/`Convert`: the `sources` list only with a memvar pragma (`b1d0eee9ac`) | `FullParseVoConcat` (full parse of the 10k-line VO concatenation) | 41.5 → 37.3 ms (before runs bimodal: 38.5–39.5 / 43.6–44.7) | 18.74 → 18.05 MB (−3.7%), every run | kept |
| OI-023 | `IsAtAccessorBodyEnd`: one `AccessorKeywordOffset` scan for property and event accessor lines (`69658ba592`) | `AccessorHeavy` (500 multi-line properties) | 47.41 → 47.95 ms (Error 0.94) | 21.66 MB both | kept, no measurable effect (simpler code, same answers) |
| OI-023 | `HasTypeClauseOnLine` one-entry memo | `MemvarHeavy` (2,000 `PRIVATE` lines, memvar option on) | 10.41 → 10.26 ms (Error ≈ 0.20) | 5.63 MB both | dropped (no gain beyond noise; it added parser state); the `after*.md` MemvarHeavy rows of `perf/micro/oi023/` were measured with the dropped memo |
| OI-024 | `XsCommandWords.HeaderEntry` keeps length and a content fingerprint instead of the `SourceText` (`9efdae2033`, `0a8a1129e8`) | mechanism (ruling R-2): `HeaderSet_DoesNotKeepTextAlive` (weak reference), `HeaderSet_SameLengthAndTimestamp_ChangedText_IsReadAgain` | – | the old cache could hold up to 4,096 header texts | kept |
| OI-025 | `XsRuleWords`: abbreviated lookup by a packed four-character `ulong` key instead of `Substring(0, 4)` (`eb91f96241`) | `CommandHeavy` (2,000 standard-header command lines, every line a `UdcStatement`) | 7.99 → 8.09 ms (Error 0.18) | 3.53 → 3.43 MB, every run | kept |

- OI-024 first used `SourceText.GetContentHash()` (XxHash128). The closing A/B showed `codeAnalysisLoadMs` (load plus the
  first parse of a 10-line file in a fresh net472 process) 220.8 → 227.5 ms; Task 6b replaced the fingerprint by
  `StringComparer.Ordinal.GetHashCode` of the string `ForHeader` already reads (same semantics; a 32-bit collision between
  two header versions of equal length and timestamp would reuse the old words). A bisect then showed that the load check
  cannot resolve the remaining difference: the before tree with the new `XsCommandWords.cs` measures like the before
  tree, the minimums are equal on both sides (232–237 ms), and an A/A check with identical binaries differs by 26 ms in
  the median. The field is judged within noise.
- OI-025's key is never finer than the old `OrdinalIgnoreCase` bucket (checked over all BMP characters; only U+017F folds
  coarser, and the unchanged `StartsWith` filter behind the lookup rejects it), and rule words cannot contain surrogates
  (they are collected with `char.IsLetter`/`IsLetterOrDigit`).

### 3.2 Gate run and suite on the step's head (`0a8a1129e8`)

Corpus run `--gate` with the oracle (pinned): baseline new 0, changed 0, fixed 0; in-scope U 0, every in-scope M
`xsparser:*`, in-scope V 0; foreign U 149 / M 394 / V 1, invalid U 20 / M 20 / V 0; gate PASS; harness exit 0
(`perf/final/gate-run.md`). Test suite: 10,599 passed, 0 failed (2 m 20 s; the step added 49 tests).

### 3.3 Closing A/B

Before: the step's head `11f5c3d119` in a temporary worktree with the three parser files of Tasks 4, 5 and 7
(`XsTokenAdapter.cs`, `XsLanguageParser.Accessors.cs`, `XsCommandWords.cs`) restored from `88500ebb37`, so both sides run
the same bench and guard and differ only in the code items. After: `11f5c3d119` (Task 6b's change is measured by the load
check of §3.1 only). `XSharp.Syntax.Bench.exe --all --net48 --affinity FFFF --seed 4711`, interleaved before1, after1,
before2, after2 (18:33–20:58), then `--keystroke-only --edits 5000`, four pairs. Every run exit 0, `processCheck` `ok`.
Evidence: `perf/final/` (JSONs, the per-edit CSVs `*.keystroke-new.csv.gz`, `gate-run.md`, `load-check.md`).

| Measurement (ms) | before1 | after1 | before2 | after2 | median before | **median after** |
|---|---:|---:|---:|---:|---:|---:|
| **Gate 0: net48 incremental p95 with diagnostics** | 2.523 | 2.223 | 2.500 | 2.251 | 2.511 | **2.237** |
| net48 `WithChangedText` p95 | 2.281 | 1.619 | 2.179 | 1.760 | 2.230 | 1.690 |
| net48 concat-vo `WithChangedText` p95 | 3.316 | 3.232 | 2.842 | 3.172 | 3.079 | 3.202 |
| net48 concat-vo without GC edits p95 | 0.705 | 0.702 | 0.690 | 0.696 | 0.698 | 0.699 |
| net48 concat-core `WithChangedText` p95 | 1.888 | 1.485 | 1.708 | 1.626 | 1.798 | 1.555 |
| net48 concat-core without GC edits p95 | 0.682 | 0.584 | 0.768 | 0.650 | 0.725 | 0.617 |
| net48 concat-vo with diagnostics p95 | 3.631 | 3.484 | 3.341 | 3.305 | 3.486 | 3.394 |
| net48 edits with a GC (of 2,000) | 95 | 93 | 95 | 93 | 95 | 93 |
| **full parse new parser, net48** | 3,293 | 3,312 | 3,469 | 3,273 | 3,381 | **3,292** |
| **lex + XsParser, net48** | 9,917 | 10,011 | 10,099 | 10,050 | 10,008 | **10,031** |
| full parse new parser, net9 BenchmarkDotNet | 1,848 | 1,886 | 1,898 | 1,852 | 1,873 | 1,869 |
| ANTLR + transform, net9 | 72,074 | 72,833 | 73,091 | 72,545 | 72,583 | 72,689 |
| `codeAnalysisLoadMs` | 221.7 | 229.0 | 219.8 | 226.0 | 220.8 | 227.5 (within noise, §3.1) |
| net9 real-corpus 10k p95 | 0.671 | 0.665 | 0.646 | 0.685 | 0.659 | 0.675 |

5,000 edits per document (P3), four pairs, median (min–max): aggregate p95 with diagnostics 2.528 (2.486–2.644) → 2.619
(2.563–2.722); aggregate `WithChangedText` p95 1.856 (1.768–1.985) → 2.041 (1.931–2.183); concat-vo 3.079 → 3.088;
concat-vo without GC edits 0.700 → 0.696; concat-core 1.669 → 1.649. The 5k aggregate differences (+0.09, +0.19 ms) are
inside the A/A spreads of Task 3 (0.43 and 0.49 ms).

**Gate 0** (spec §2.1 item 3): incremental p95 with diagnostics 2.237 ms < 10 ms; full parse 3,292 ms ≤ lex + XsParser
10,031 ms. **Pass.** No field is worse by R-1 (the load field by the ruling in §3.1).

**The first closing A/B** (15:43–18:12, with the Task 2b guard) is kept only as a record (not in the evidence): every run
ended with `processCheck` mismatch because the bench had drifted to 0xFFFFF; its net48 keystroke child had been put back
on 0xFFFF at its start and ended pinned, the bench-process numbers did not. It led to Task 2c.

## 4. Open items

- Done: OI-020, OI-021 (explained, §1.3), OI-022, OI-023 (accessor merge; the memo dropped), OI-024, OI-025, OI-026.
- New: OI-110 (GC pauses during a keystroke, the gen0 cost since W4; target IDE integration), OI-112 (bench hygiene and
  test gaps from the task reviews), OI-111 (the keystroke child
  counts collections across both timed calls; target the next bench change).

## 5. Measurement protocol as run

Release builds; the scratchpad launcher `pinned-run.ps1` pins the bench to 0xFFFF right after the start, `--affinity
FFFF` pins it again in `Main` (from Task 2c on); the bench opts itself and its children out of EcoQoS, pins each child at
its start and re-pins every 500 ms. Seed 4711 throughout (the gate seed was used once, by the Task 2c drift check, which
is a correctness check and not evidence). Interleaved before/after; micro-benchmarks four pairs. Temporary worktrees
(`xs-perf-w3`, `xs-perf-w4`, `xs-perf-before`) built with the main checkout's bootstrap `csc` and old-side
`Artifacts\Shared`, removed and pruned afterwards.

## 6. Rulings of the step

Plan rulings R-1 to R-4 were approved by the user. Made during execution: Tasks 2b, 2c and 6b added; R-1 amended for
micro-benchmarks (four pairs, median); Task 3's verdict (first row 1, reclassified as row 3 by the final review; scope decision pending); the OI-023 memo dropped; the closing
A/B's before tree built from the head with the old parser files; `codeAnalysisLoadMs` judged within noise.

## 7. gen0 spike (OI-110, user decision 2026-10-23)

**Question.** Why does a gen0 collection inside an `IncrementalMember` reparse cost about 4.5 ms since W4 (W3 2.75 ms,
§1.3)? Candidates: more young objects survive per reparse, more allocation per reparse, or the reparse writes into old
objects so that the collection scans more of the old heap.

**Probe (throwaway, `perf/gen0-spike/`).** A small console program (`gen0probe`, net9.0 and net48, outside the repo; its
source is kept as text) loads the netstandard2.0 `XSharp.CodeAnalysis.dll` of W3 (`e8571f523a`), W4 (`1c5537b0c4`) and the
head, replays the Task 8 edit list of concat-vo (5,000 timed edits, seed 4711) and records per edit the
`WithChangedText` time, the outcome, the collections inside the call and, on net9, the allocated bytes and the
collection's generation, promoted bytes and pause (`GC.GetGCMemoryInfo`). Two modes: **fixed**, every edit applied to
the tree of the original text, as the bench and its child do (`Baseline.prg` `Keystroke.RunNew`, `Measurements.RunEdits`);
**chain**, every edit applied to the tree and text the previous edit produced, as an editor does. Two rounds, the three
versions interleaved, each process pinned to 0xFFFF and re-pinned every 500 ms.

**Results (concat-vo, median over two runs of 5,000 edits each).**

| net48 | gen0 collection inside the reparse (reparse ≥ 1 ms), median | edits whose reparse takes ≥ 3 ms | p95 | p95 without GC edits |
|---|---|---|---|---|
| fixed: W3 / W4 / head | 2.95 / 4.29 / 4.31 ms | 4.29 / 5.17 / 5.08% | 2.36 / 3.23 / 3.12 ms | 0.69 / 0.70 / 0.71 ms |
| chain: W3 / W4 / head | 2.92 / 2.81 / 2.94 ms | 4.12 / 4.23 / 3.96% | 2.18 / 2.38 / 2.18 ms | 0.72 / 0.73 / 0.79 ms |

| net9 | gen0 pause, median | promoted bytes per gen0, median | allocated per `IncrementalMember` reparse |
|---|---|---|---|
| fixed: W3 / W4 / head | 5.18 / 6.31 / 6.00 ms | 6.4 / 8.6 / 8.4 MB | 117 / 120 / 120 KB |
| chain: W3 / W4 / head | 5.06 / 4.93 / 5.01 ms | 7.7 / 6.5 / 7.0 MB | 127 / 130 / 130 KB |

**Answer.**
- The W4 step of the gen0 cost (and with it the per-document p95 step of §1.3) appears only in the **fixed** pattern,
  on both runtimes: there a gen0 collection promotes about a third more (net9 6.4 → 8.6 MB) and pauses longer. In the
  **chain** pattern, which is what an editor does, the gen0 cost is the same for W3, W4 and the head (net48 2.8–2.9 ms,
  net9 about 5.0 ms), and so are the p95 and the share of slow edits.
- The allocation per reparse is the same in all versions (117–130 KB): the step is not more allocation.
- Likely mechanism (not verified with a heap dump): in the fixed pattern every reparse starts from the same long-lived
  tree, and whatever it creates on that tree on the way (red nodes or other lazily filled state of the old tree, which
  the tree keeps) stays reachable from the old generation, so each gen0 promotes it; W4's full statement nodes give that
  path more nodes. An editor replaces the tree with every keystroke, so the state dies with the old tree.
- **Consequence:** OI-110's gen0 part is a property of the bench's fixed-tree edit pattern, not of the parser in an
  editor. No parser change follows from it. The remaining question for the real editor (VS background GC on a much
  larger heap) stays with Gate 1 criterion 2. The bench should also measure the editor pattern (OI-113): the Gate 0 field
  keeps its fixed-tree definition (W0–W5 comparability), a chained field is added next to it.

## 8. Editor-pattern field and GC per call (OI-111, OI-113)

**Change.** Spec `2026-10-23-bench-editor-pattern-design.md`, plan `../plans/2026-10-23-bench-editor-pattern.md`.
`7e823c42f6` (OI-111): the net48 keystroke child also reads the collection counts between `WithChangedText` and
`GetParseDiagnostics`; the breakdown gets `gcEditsInReparse`, `gcEditsInDiagnostics` and `withoutGcInReparse`,
`keystroke-new.csv` appends `gen0d;gen1d;gen2d`. `0a6d8cbb6b` (OI-113): `newkeystroke … chain` applies every edit to the
previous edit's text (`WithChanges`) and tree, positions clamped to the current text; the bench runs the child twice and
writes `keystrokeNet48.newParserChained` next to `newParser` (`"pattern": "fixed"` / `"chained"`). `ebd3a2e1a2` (final
review): the edit list keeps positions off the gap between CR and LF of the original text, but the earlier chained
inserts shift the text, so 2–4% of the chained edits had landed between CR and LF, which no editor caret can do; the
child now moves such a position in front of the CR on the current text too. Existing fields keep their meaning; the
parser did not change.

**Runs.** Release build of `ebd3a2e1a2`, `--keystroke-only [--edits 5000] --affinity FFFF --seed 4711`, two runs per
size, started through the pinning launcher; all four exit 0 with `processCheck` `ok`. A 5,000-edit run now takes about
50 s (13 s before: the second child, and the chained child's `GetParseDiagnostics`, see below). Every chained CSV
position equals a replay of the edit list with the child's rules, and no chained edit lies between CR and LF
(`crlf-check.txt`). Evidence: `phase1-evidence/perf/editor-pattern/` (JSONs, both CSVs per run gzipped, `breakdown.tsv`
from `keystroke-breakdown.py`, `per-call.tsv`, `per-generation.txt` and `crlf-check.txt` with the scripts that wrote
them, the diagnostics probe). A first set of runs on `0a6d8cbb6b`, before the CR/LF fix, gave the same picture; it is
not kept.

**Numbers (net48, ms, run 1 / run 2).**

| concat-vo | fixed 1k | chained 1k | fixed 5k | chained 5k |
|---|---|---|---|---|
| p95 `withChangedText` | 3.58 / 3.87 | 2.66 / 3.05 | 3.39 / 2.91 | 2.44 / 2.49 |
| p95 without GC edits (`withoutGc`) | 0.78 / 0.82 | 0.79 / 0.82 | 0.76 / 0.73 | 0.84 / 0.84 |
| p95 without a collection in the reparse (`withoutGcInReparse`) | 0.78 / 0.82 | 0.79 / 0.82 | 0.76 / 0.73 | 0.85 / 0.86 |
| edits with a collection in the reparse (`gcEditsInReparse.any`) | 46 / 43 | 52 / 53 | 234 / 225 | 245 / 249 |
| edits with a collection in `GetParseDiagnostics` | 2 / 5 | 49 / 49 | 14 / 16 | 593 / 584 |
| edits whose reparse takes ≥ 3 ms | 5.4 / 5.2% | 4.3 / 5.2% | 5.24 / 5.00% | 4.42 / 4.50% |
| p95 `withDiagnostics` | 3.89 / 4.15 | 11.89 / 11.20 | 3.97 / 3.49 | 8.74 / 8.73 |

| concat-core | fixed 1k | chained 1k | fixed 5k | chained 5k |
|---|---|---|---|---|
| p95 `withChangedText` | 1.77 / 2.38 | 1.73 / 1.78 | 1.80 / 1.77 | 2.00 / 2.15 |
| p95 without GC edits | 0.73 / 0.88 | 0.82 / 0.89 | 1.29 / 1.01 | 1.28 / 1.23 |
| p95 without a collection in the reparse | 0.73 / 0.88 | 0.82 / 0.91 | 1.30 / 1.01 | 1.36 / 1.38 |
| edits with a collection in the reparse | 40 / 43 | 43 / 42 | 203 / 205 | 222 / 227 |
| edits with a collection in `GetParseDiagnostics` | 5 / 1 | 68 / 70 | 25 / 24 | 753 / 748 |
| p95 `withDiagnostics` | 2.05 / 2.57 | 4.61 / 5.13 | 2.39 / 2.21 | 7.05 / 7.27 |

Collections inside the reparse by their highest generation, pooled over the two 5k runs (10,000 edits per document):
share of the edits and median `withChangedText` ms (`per-generation.txt`, which also has the 1k runs):

| | gen0 only | gen1 | gen2 |
|---|---|---|---|
| concat-vo fixed | 1.95%, 4.51 | 1.54%, 19.7 | 1.10%, 70.9 |
| concat-vo chained | 2.18%, 3.19 | 2.16%, 34.9 | 0.60%, 71.4 |
| concat-core fixed | 2.74%, 3.37 | 1.01%, 11.1 | 0.33%, 15.8 |
| concat-core chained | 2.60%, 3.04 | 1.61%, 5.0 | 0.28%, 5.8 |

**Findings.**
- **GC per call (OI-111).** In the fixed pattern 89–98% of the GC edits have their collection inside the reparse
  (concat-vo 5k: 234 of 247, 225 of 241), so the "`WithChangedText` ≥ 1 ms" proxy of §1.3 counted the right edits. In
  the fixed pattern the p95 without a collection in the reparse equals the p95 without GC edits within 0.01 ms; in the
  chained pattern it is up to 0.15 ms higher (concat-core), because it keeps the edits whose only collection ran in
  `GetParseDiagnostics`. The fixed numbers match the step's head: 5k concat-vo p95 3.39 and 2.91 ms against 3.18–3.40 ms
  for the head in §1.3; the 2.91 ms run is the knee of §1.3 again (225 of 5,000 edits with a collection in the reparse,
  4.5%, against 234).
- **The chained field reproduces the gen0 spike (§7).** A gen0 collection inside the concat-vo reparse costs 3.2 ms
  chained against 4.5 ms fixed (§7 head: 2.94 / 4.31 ms), the share of concat-vo edits whose reparse takes 3 ms or more
  is 4.4–4.5% chained against 5.0–5.2% fixed at 5k (§7: 3.96 / 5.08%), the concat-vo p95 without GC edits is
  0.79–0.84 ms chained and 0.73–0.82 ms fixed (§7 chain: 0.79 ms), and the 5k concat-vo p95 is 2.44–2.49 ms chained
  against 2.91–3.39 ms fixed (§7: 2.18 / 3.12 ms).
- **gen1 is costlier in the chained pattern** for concat-vo (34.9 against 19.7 ms; 1k: 36.3 against 21.6 ms), as spec
  §2.2 expected; for concat-core it is the other way round (5.0 against 11.1 ms). The concat-core gen2 medians rest on
  28–33 collections per pooled set and are not stable: here 5.8 ms chained against 15.8 ms fixed, 65 ms chained in the
  first set of runs. The bench does not compensate.
- **The chained reparse keeps the outcome mix**: no `FullParse` in either pattern, `IncrementalMember` 83–84% chained
  against 82–83% fixed, so the change information reaches the incremental parser.
- **New: `GetParseDiagnostics` grows with the chain** (median per fifth of the 5k edits, `per-generation.txt`: concat-vo
  0.57–0.60 → 1.96–1.97 ms, concat-core 0.66 → 2.42–2.66 ms; fixed 0.001 ms throughout), and with it the collections
  inside it and the chained `withDiagnostics` p95 (concat-vo 8.7–11.9 ms, concat-core 4.6–7.3 ms). The cause is the edit
  list, not the incremental parser: the random one-character inserts are never undone, so the chained text collects
  syntax errors (concat-core: 1 diagnostic after the first edit, 369 after 1,000, 1,651 after 5,000 edits, warm-up
  included), and the first `GetParseDiagnostics` of a tree with about a thousand diagnostics costs 1–3 ms whether the
  tree is the chained one or a full parse of the same text (net9 probe `diagprobe` on concat-core, its output
  `diagprobe-ks5k-1.txt`). At every checkpoint the chained tree and the full parse report the same number of
  diagnostics. An editor's user removes errors as they type, so the chained `withDiagnostics`, `diagnosticsOnly` and
  `gcEditsInDiagnostics` describe an unrealistic document; compare the two patterns by the reparse fields only
  (OI-114).

**Consequence.** At 5k edits the editor-pattern p95 of the reparse is 2.4–2.5 ms for concat-vo (fixed 2.9–3.4 ms) and
2.0–2.2 ms for concat-core (fixed 1.8 ms); without a collection in the reparse both patterns stay at about 0.8 ms
(concat-vo) and 1.0–1.4 ms (concat-core). The Gate 0 field stays the fixed-tree aggregate. OI-111 and OI-113 are done;
OI-114 records the error-collecting edit list of the chained field.

## 9. Insert-undo chain and isolated memory measurement (OI-114, OI-097, OI-115)

**Change.** Spec `2026-10-23-bench-hygiene-memory-undo-design.md`, plan
`../plans/2026-10-23-bench-hygiene-memory-undo.md`. `a77382c3dd` (OI-097): `memoryPerKLineKB.newParser` is measured by
the hidden bench mode `--retained-memory` in a fresh, pinned child process (`processes` command `retained-memory`); the
child start of `RunBaseline` is shared (`RunChild`).
`653b6625bc` (OI-114): with `chain`, the child undoes every insert untimed right after it (deletion, `WithChangedText`
and `GetParseDiagnostics` on the chained tree), so every timed insert starts from the original text and from the chained
tree; the chained JSON gets `"chainEdit": "insert-undo"` and `"chainRestored"`, and the chained child is recorded as
`newkeystroke chain`. `936185b16c` (OI-115): `XsParserBaseline breakdown <csv>` and a deterministic test of the per-call
GC counts. The fixed field, the Gate 0 field and the parser did not change.

**OI-097 diagnosis.** Temporary logging in `RetainedBytesNewParser` (not committed) over eight full-suite runs, 16
calls: no call measured negative, so the cause stays unconfirmed (spec §2.1: inconclusive, the fix goes ahead). The
logs show the effect the fix removes: with the trees released after the measurement, the heap is 107 KB below to 45 KB
above its `before` value, against 229–381 KB for the trees of the smoke corpus, so the in-process figure moves by up to
a third of what it measures with the history of the test host (heap about 612–622 MB). Evidence `oi097-diagnosis.txt`.

**Runs.** Release build of `936185b16c`, `--keystroke-only [--edits 5000] --affinity FFFF --seed 4711`, two runs per
size, through the pinning launcher; all four exit 0, `processCheck` `ok`, `chainRestored` true, `processes` names
`newkeystroke` and `newkeystroke chain`. One pinned `--retained-memory` over the whole corpus (2,358 files, 449,306
lines). Evidence: `phase1-evidence/perf/insert-undo/` (JSONs, both CSVs per run gzipped, `breakdown.tsv`,
`per-call.tsv`, `per-generation.txt` with the scripts of `editor-pattern/`, `retained-memory.json`).

**Numbers (net48, ms, run 1 / run 2).**

| concat-vo | fixed 1k | chained 1k | fixed 5k | chained 5k |
|---|---|---|---|---|
| p95 `withChangedText` | 3.31 / 3.06 | 3.51 / 3.69 | 3.05 / 3.09 | 3.41 / 3.55 |
| p95 without GC edits | 0.76 / 0.71 | 0.71 / 0.72 | 0.71 / 0.71 | 0.72 / 0.74 |
| p95 without a collection in the reparse | 0.76 / 0.71 | 0.71 / 0.73 | 0.71 / 0.71 | 0.72 / 0.74 |
| edits with a collection in the reparse | 46 / 47 | 42 / 49 | 235 / 223 | 247 / 219 |
| edits with a collection in `GetParseDiagnostics` | 5 / 3 | 2 / 4 | 18 / 16 | 18 / 16 |
| edits whose reparse takes ≥ 3 ms | 5.2 / 5.3% | 5.3 / 5.8% | 5.06 / 5.10% | 5.34 / 5.30% |
| p95 `withDiagnostics` | 3.74 / 3.88 | 3.77 / 4.00 | 3.60 / 3.53 | 3.68 / 3.95 |

| concat-core | fixed 1k | chained 1k | fixed 5k | chained 5k |
|---|---|---|---|---|
| p95 `withChangedText` | 2.11 / 1.68 | 2.03 / 1.93 | 1.78 / 1.73 | 2.24 / 2.57 |
| p95 without GC edits | 1.09 / 0.95 | 0.88 / 0.90 | 1.32 / 1.29 | 1.36 / 1.38 |
| p95 without a collection in the reparse | 1.09 / 0.93 | 0.88 / 0.90 | 1.32 / 1.29 | 1.36 / 1.38 |
| edits with a collection in the reparse | 41 / 40 | 38 / 37 | 212 / 210 | 208 / 213 |
| edits with a collection in `GetParseDiagnostics` | 5 / 5 | 8 / 7 | 22 / 24 | 25 / 27 |
| p95 `withDiagnostics` | 2.28 / 2.14 | 3.30 / 2.38 | 2.20 / 2.07 | 3.04 / 3.29 |

Collections inside the reparse by their highest generation, pooled over the two 5k runs: share of the edits and median
`withChangedText` ms (`per-generation.txt`, which also has the 1k runs):

| | gen0 only | gen1 | gen2 |
|---|---|---|---|
| concat-vo fixed | 1.86%, 4.00 | 1.70%, 18.9 | 1.02%, 64.6 |
| concat-vo chained | 2.08%, 4.34 | 1.67%, 33.2 | 0.91%, 61.5 |
| concat-core fixed | 2.69%, 3.05 | 1.14%, 10.2 | 0.39%, 4.3 |
| concat-core chained | 2.34%, 3.86 | 1.20%, 9.4 | 0.67%, 16.5 |

**Findings.**
- **The chained text keeps no errors (OI-114).** `GetParseDiagnostics` stays flat: its median per fifth of the edits is
  0.002–0.005 ms in both patterns and every run (§8: 0.6 → 2.0–2.7 ms chained). The chained diagnostics fields now match
  the fixed ones: 16–27 edits per 5k document with a collection in `GetParseDiagnostics` (§8: 584–753), p95
  `withDiagnostics` concat-vo 3.68–3.95 ms against 3.53–3.60 ms fixed (§8: 8.7–11.9 ms).
- **The reparse decisions are the same edit by edit.** The chained outcome counts equal the fixed ones exactly (for
  example concat-vo 5k: `IncrementalMember` 4,146, `Incremental` 389, `IncrementalMemberRange` 230 in both patterns):
  the same text and change give the same reparse; only the tree it starts from is a different object graph. Without a
  collection in the reparse both patterns cost the same (concat-vo 0.71–0.74 ms, concat-core 0.88–1.38 ms).
- **New: at 5k edits the insert-undo chain pays the gen0 cost like the fixed pattern.** A gen0 collection inside the
  concat-vo reparse costs 4.3 ms chained against 4.0 ms fixed, pooled (per run 4.14 / 4.41 against 4.23 / 3.75 ms, so
  the two overlap; the fixed value itself moves between sessions, 4.5 ms in §8; §8's accumulating chain: 3.2 ms); the
  share of concat-vo edits whose reparse takes 3 ms or more is 5.30–5.34% chained against 5.06–5.10% fixed, and the 5k
  concat-vo p95 is 3.41–3.55 ms chained against 3.05–3.09 ms fixed. concat-core shows the same at both sizes (gen0 3.86
  against 3.05 ms at 5k, 4.31 against 3.07 ms at 1k). The 1k concat-vo runs only partly agree: gen0 4.05 ms chained
  against 4.86 ms fixed (per run 4.44 / 3.93 against 4.89 / 4.86), between the accumulating chain and the fixed
  pattern. So the lower gen0 cost of §7's chain is not a property of chaining trees as such, and §7's explanation (state
  created on a long-lived tree stays reachable from the old generation) does not cover the result: every tree of the
  insert-undo chain lives for one edit only. What makes the difference is **not separated**: the insert-undo chain
  differs from the accumulating one both in its text (it stays valid instead of drifting and collecting errors) and in
  the untimed reparse and `GetParseDiagnostics` of the undo between two timed inserts, which doubles the allocation per
  timed edit and changes which young objects are alive when a timed gen0 collection comes. OI-110's gen0 part is
  therefore open again (OI-116).
- **gen1 and gen2** rest on 8–170 collections per pooled set; the concat-vo gen1 median is 33.2 ms chained against
  18.9 ms fixed at 5k but 35.0 against 37.4 ms at 1k, and the concat-core gen2 medians move between runs (4–17 ms). No
  conclusion is drawn from them.
- **Retained memory in the fresh process:** 341,634,136 bytes for 449,306 lines, **742.54 KB/KLine**. The perf step's
  `--all` runs, which measured in the bench process of their run (not in a test host), gave 742.36–742.39 KB/KLine
  (`perf/final/`) on the same corpus, Phase 0
  665.5 KB/KLine before W1–W5 made more nodes full nodes. The figure keeps its meaning; in the test host it no longer
  depends on the tests that ran before.
- **Suite:** five consecutive full-suite runs on `936185b16c`, all green (10,620 each, 2 m 22 s to 2 m 37 s;
  `suite-runs.txt`), the OI-097 criterion of spec §3.

**Consequence.** OI-097, OI-114 and OI-115 are done. The chained field is now an editor-like field in all its parts and
the comparison basis for the editor pattern; it does not support §7's conclusion that the W4 gen0 step is only a bench
artifact. Whether the gen0 cost of W4 is real for the IDE depends on what made §7's chain cheaper (its drifting text or
the absence of work between timed edits), which no run here separates; OI-116 hands the choice of edit model, and of a
probe that separates the two causes, to the user before Gate 1.

## 10. OI-116 probe: what makes the accumulating chain's gen0 collections cheaper

**Question.** Spec `2026-10-25-oi116-gen0-cause-probe-design.md`, plan `../plans/2026-10-25-oi116-gen0-cause-probe.md`.
In the net48 keystroke child a gen0 collection inside the concat-vo reparse costs about 4.0–4.5 ms in the fixed pattern
and in the insert-undo chain (§9), but 2.9–3.2 ms in the accumulating chain (§7, §8). The two chains differ in **(a)**
the text (the accumulating chain's text drifts and collects syntax errors, the insert-undo chain's text is the original
again before every timed insert) and in **(b)** the untimed work between two timed inserts (the insert-undo chain runs
an untimed reparse and `GetParseDiagnostics`, the accumulating chain nothing). §9 did not separate them.

**Probe (throwaway, `perf/oi116-probe/`).** A copy of §7's `gen0probe` (net48 and net9.0, workstation and concurrent GC,
optimized, outside the repo; source kept as text) loads the head's Release netstandard2.0 `XSharp.CodeAnalysis.dll`
(`936185b16c`; no `src/` change since) by reflection and replays the edit list of §9's run ks5k-1 (seed 4711, 5,000
timed and 100 warm-up edits per document, concat-core and concat-vo). Every edit, warm-up included, is timed as in the
child's `Keystroke.RunNew` (`WithChangedText`, then `GetParseDiagnostics`, collection counts before, between and after;
clamp and CR/LF rule on the current base text), then the mode's untimed step runs:

| Mode | Base of the timed insert | Untimed step after it | Text before the next edit |
|---|---|---|---|
| `fixed` | the original text and tree | none | the original |
| `chain` | the previous edit's text and tree | none | drifts |
| `chain-discard` | as `chain` | the same change reparsed again on the previous tree, `GetParseDiagnostics`, result dropped | drifts |
| `chain-undoredo` | as `chain` | undo (deletion, reparse, `GetParseDiagnostics`), then redo of the insert (reparse, `GetParseDiagnostics`); the redo is the next base | drifts |
| `undo` | the previous edit's text and tree | undo (deletion, reparse, `GetParseDiagnostics`); the undo is the next base | the original |
| `undo-nodiag` | as `undo` | the undo without `GetParseDiagnostics` | the original |

`chain` and `undo` repeat §8 and §9 in the same session; `chain-discard` adds (b)'s work to the accumulating chain
without a surviving untimed tree, `chain-undoredo` adds it with a surviving untimed base, `undo-nodiag` removes the
diagnostics part of (b) from the insert-undo chain. Each process opts itself out of EcoQoS and checks at the end that
its text is the original (`fixed`, `undo*`) or the original plus every insert in list order (`chain*`); a smoke run on a
hand-written list passed in all modes, and the check reported a mismatch when its expectation was flipped on purpose.

**Runs.** 2 runtimes × 2 rounds × 6 modes = 24 processes (`runner.ps1.txt`), the modes interleaved in a fixed order,
each process pinned to 0xFFFF right after the start and re-pinned every 500 ms. All 24 exit 0 with `repins=1` (the mask
never drifted after the first set), `consistent=true`, the probe's own affinity `0xFFFF` and the EcoQoS opt-out in
effect; every CSV has 10,000 rows (`runs.txt`, `check-runs.sh.txt`). Analysis: `analyze.py` → `analysis.txt`
(gen0-only = a collection inside `WithChangedText` with gen0 > 0 and gen1 = gen2 = 0; nearest-rank p95 as
`Json.Percentile`).

**Numbers (net48, pooled over both rounds, 10,000 timed edits per document; per round in parentheses, r1 / r2).**

| concat-vo | gen0-only edits | gen0-only median ms | reparse ≥ 3 ms | p95 ms | p95 without a collection in the reparse |
|---|---|---|---|---|---|
| `fixed` | 1.76% | 4.27 (4.17 / 4.42) | 4.94% (4.78 / 5.10) | 2.93 (2.69 / 3.10) | 0.70 |
| `chain` | 2.12% | 3.03 (3.06 / 3.01) | 4.05% (4.28 / 3.82) | 2.16 (2.43 / 1.23) | 0.81 |
| `chain-discard` | 2.05% | 2.70 (2.75 / 2.61) | 3.65% (3.66 / 3.64) | 1.82 (1.76 / 1.87) | 0.79 |
| `chain-undoredo` | 2.11% | 2.66 (2.90 / 2.48) | 3.56% (3.68 / 3.44) | 2.04 (2.04 / 2.01) | 0.79 |
| `undo` | 2.20% | 4.04 (4.14 / 3.87) | 5.68% (5.96 / 5.40) | 3.60 (3.87 / 3.36) | 0.72 |
| `undo-nodiag` | 2.09% | 4.09 (4.18 / 4.05) | 5.54% (5.66 / 5.42) | 3.51 (3.53 / 3.45) | 0.71 |

| concat-core | gen0-only edits | gen0-only median ms | reparse ≥ 3 ms | p95 ms | p95 without a collection in the reparse |
|---|---|---|---|---|---|
| `fixed` | 2.64% | 3.05 (2.92 / 3.13) | 3.36% (3.12 / 3.60) | 1.66 (1.57 / 1.73) | 1.24 |
| `chain` | 2.62% | 2.66 (2.65 / 2.66) | 2.83% (2.84 / 2.82) | 1.83 (1.88 / 1.80) | 1.38 |
| `chain-discard` | 2.30% | 2.64 (2.55 / 2.70) | 3.03% (3.00 / 3.06) | 1.91 (1.91 / 1.92) | 1.08 |
| `chain-undoredo` | 2.07% | 2.72 (2.72 / 2.71) | 3.05% (2.88 / 3.22) | 1.89 (1.87 / 1.94) | 1.35 |
| `undo` | 2.25% | 4.04 (4.14 / 3.99) | 4.51% (4.48 / 4.54) | 2.22 (2.09 / 2.34) | 1.31 |
| `undo-nodiag` | 2.42% | 3.99 (3.89 / 4.07) | 4.54% (4.26 / 4.82) | 2.31 (2.17 / 2.68) | 1.24 |

gen1 and gen2 counts and medians are in `analysis.txt` (not used for the verdict, spec §2.3). The `chain*` modes keep
§8's growing `GetParseDiagnostics` (median 1.3–1.6 ms, about 1,150–1,500 edits per pooled document with a collection in
it); `fixed` and `undo*` stay at 0.001 ms.

**net9 (mechanism; pooled; gen0-only collections inside `WithChangedText`).**

| | concat-vo: gen0 pause, median | promoted per gen0, median | allocated per timed reparse | per untimed step | concat-core: gen0 pause | promoted | per timed reparse | per untimed step |
|---|---|---|---|---|---|---|---|---|
| `fixed` | 6.73 ms | 7.28 MB | 112 KB | 0 | 4.34 ms | 1.92 MB | 135 KB | 0 |
| `chain` | 4.56 ms | 5.18 MB | 124 KB | 0 | 3.47 ms | 2.27 MB | 143 KB | 0 |
| `chain-discard` | 4.40 ms | 3.65 MB | 124 KB | 939 KB | 3.20 ms | 2.02 MB | 143 KB | 1,172 KB |
| `chain-undoredo` | 4.49 ms | 5.12 MB | 124 KB | 1,901 KB | 3.16 ms | 2.00 MB | 143 KB | 2,376 KB |
| `undo` | 6.10 ms | 8.33 MB | 112 KB | 120 KB | 5.11 ms | 2.98 MB | 135 KB | 139 KB |
| `undo-nodiag` | 5.79 ms | 7.49 MB | 112 KB | 120 KB | 4.99 ms | 3.13 MB | 135 KB | 139 KB |

**net9 timing (pooled; per round in parentheses, r1 / r2).**

| net9 concat-vo | gen0-only edits | gen0-only median ms | reparse ≥ 3 ms | p95 ms | p95 without a collection in the reparse |
|---|---|---|---|---|---|
| `fixed` | 0.81% | 16.56 (17.20 / 16.35) | 3.64% | 0.50 | 0.40 |
| `chain` | 1.52% | 16.54 (16.62 / 16.32) | 3.49% | 0.53 | 0.44 |
| `chain-discard` | 1.56% | 12.11 (15.17 / 8.18) | 3.20% | 0.51 | 0.43 |
| `chain-undoredo` | 1.30% | 16.18 (16.73 / 7.98) | 3.10% | 0.51 | 0.45 |
| `undo` | 0.99% | 16.98 (17.04 / 16.84) | 3.72% | 0.47 | 0.40 |
| `undo-nodiag` | 1.00% | 16.80 (17.06 / 16.17) | 4.01% | 0.50 | 0.40 |

| net9 concat-core | gen0-only edits | gen0-only median ms | reparse ≥ 3 ms | p95 ms | p95 without a collection in the reparse |
|---|---|---|---|---|---|
| `fixed` | 1.23% | 4.96 (4.81 / 5.08) | 3.43% | 1.42 | 1.01 |
| `chain` | 1.35% | 3.99 (3.85 / 4.14) | 3.09% | 1.27 | 0.93 |
| `chain-discard` | 1.08% | 3.81 (3.97 / 3.81) | 2.49% | 1.02 | 0.87 |
| `chain-undoredo` | 0.80% | 3.63 (4.36 / 3.17) | 2.28% | 0.93 | 0.80 |
| `undo` | 0.57% | 5.73 (5.57 / 5.97) | 2.98% | 0.97 | 0.77 |
| `undo-nodiag` | 0.64% | 5.62 (5.22 / 5.74) | 2.92% | 0.99 | 0.80 |

On net9 the concat-vo gen0-only reparse times are bimodal (per round q25 3.0–9.7 ms, q75 17.5–20 ms: about half of the
collections fall into long reparses), so their median (16–17 ms in most modes, 6.5–8.2 ms in two rounds) is no measure
of the collection cost there; the pause is (`analysis.txt`, last section). concat-core is unimodal on net9. The net9
p95 is far below net48's because net9 collects gen0 less often (0.6–1.6% of the edits) and the p95 rank falls among the
edits without a collection.

**Verdict (spec §2.3).** Precondition: `chain` and `undo` differ by more than their round-to-round spread (net48
concat-vo 1.01 ms against 0.27 ms, concat-core 1.38 against 0.15 ms). Classified by the midpoint between `chain` and
`undo` (net48, pooled gen0-only median): `chain-discard` cheap (concat-vo 2.70, concat-core 2.64 ms), `chain-undoredo`
cheap (2.66, 2.72 ms), `undo-nodiag` costly (4.09, 3.99 ms), in both documents. Step 1: both dummy variants of the
accumulating chain cheap → **(a): the drifting text makes the accumulating chain cheaper**; step 2: `undo-nodiag`
costly, as (a) requires, but a weak test: on valid text `GetParseDiagnostics` allocates almost nothing (net9 untimed
step 120.0 against 120.1 KB, concat-core 138.8 against 139.0 KB), so `undo-nodiag` removes almost no allocation from the
insert-undo chain. Both documents agree. net9 check: the rule on the net9 reparse medians gives the same verdict
for both documents (concat-vo only weakly: 0.44 ms against a spread of 0.30 ms, see the bimodality above), and the gen0
pause gives the same classes on its own (cheap 3.2–4.6 ms, costly 5.0–6.1 ms). Mechanism check: the costly modes
promote more per gen0 on net9 than the cheap ones (concat-vo 7.5–8.3 against 3.7–5.2 MB, concat-core 3.0–3.1 against
2.0–2.3 MB), so there is no caveat. Probe against child (plan Review Focus 2): net48 concat-vo `chain` 3.03 ms (3.06 /
3.01) lies in §7/§8's 2.9–3.3 ms; `undo` 4.04 ms pooled and 4.14 ms in round 1 lie in §9's 3.9–4.5 ms, round 2 is
3.87 ms, 0.03 ms below. Both reference modes sit 0.1–0.3 ms below the child (`chain` 3.03 against §8's 3.10–3.24 ms,
`undo` 4.04 against §9's 4.14–4.41 ms), and the probe's `chain`–`undo` gap (1.01 ms) is close to the child's (§9's
pooled 4.34 against §8's pooled 3.19 ms: 1.15 ms); the probe is counted as comparable.

**Findings.**
- **The untimed work is not the cause.** Adding it to the accumulating chain does not make the chain's collections
  costlier: `chain-discard` allocates 7–8 times the timed reparse untimed per edit (net9 939 KB against 124 KB,
  concat-vo) and `chain-undoredo` 15–17 times with an untimed tree surviving as the next base, and both stay at or
  below `chain` (concat-vo 2.70 and 2.66 against 3.03 ms). The stronger case on the valid-text side is `fixed`: no
  untimed work at all, and still costly (concat-vo 4.27 ms); `undo-nodiag` adds little (see step 2 above).
- **On net48 the share of edits with a gen0 collection in the reparse hardly depends on the untimed allocation**
  (concat-vo 2.05–2.20% in all five chained modes, concat-core 2.07–2.62%): the collections inside the timed call follow
  the timed allocation, as spec §4 expected. This does not hold on net9 (concat-core `chain` 1.35% against `undo`
  0.57%, concat-vo 1.52% against 0.99%).
- **How the text acts is not separated (not verified with a heap dump).** On the valid text a gen0 collection inside the
  reparse promotes about 1.5 times as much as on the drifting text (net9 concat-vo 8.3 against 5.2 MB), although the
  reparse on the drifting text allocates more (124 against 112 KB). Two explanations fit, and the probe does not tell
  them apart: (1) the error-collecting text changes what a reparse builds and keeps alive; (2) the drifting text's
  timed `GetParseDiagnostics` produces short-lived garbage between two reparses (about 815 KB per edit on net9
  concat-vo, `chain-discard`'s untimed step minus its reparse; on valid text the whole undo step is 120 KB), which
  dilutes the live young objects at a gen0 collection. Both are effects of the text, so the verdict stands either way,
  but (2) would mean that any other short-lived garbage between keystrokes, as an editor process has, lowers the gen0
  cost too; `chain-discard`, which adds the most garbage without a surviving tree, promotes the least (3.65 MB). The
  collections in the untimed steps are not recorded, so the total collection rate is not measured. The fixed pattern
  on concat-core (3.05 ms, 1.9 MB promoted on net9, yet a 4.3 ms pause) does not follow the promoted-bytes ordering; it
  takes no part in the rule.
- **The reparse itself is slightly slower on the drifting text** without a collection (concat-vo p95 0.79–0.81 against
  0.71–0.72 ms), so the accumulating chain's lower p95 (2.16 against 3.60 ms) comes mainly from its cheaper and fewer
  costly collections (gen0 3.0 against 4.0 ms; 45 against 74 gen2 edits per pooled concat-vo set); its p95 sits at the
  knee (2.43 and 1.23 ms in the two rounds).

**Consequence.** The accumulating chain's cheaper gen0 collections are an artifact of its drifting, error-collecting
text, not of chaining or of the work between edits. On valid text, the case an editor's user keeps returning to, the
insert-undo chain pays about 4.0 ms per gen0 collection inside the concat-vo reparse, like the fixed pattern (4.3 ms),
in a process that allocates little else between edits. The probe ran the head only; that this is a W4 step on valid
text is inferred, not measured: in §7 W3 cost 2.95 ms fixed and 2.92 ms accumulating, so at W3 the drifting text made
no difference (and §1.3 put W3 at 2.75 ms). On that inference §7's conclusion that OI-110's gen0 part is a property of
the bench's fixed-tree pattern does not hold. For OI-116 the probe supports the insert-undo chain (§9) as the edit model
that stands for the editor rather than the accumulating chain (its gen0 cost and its diagnostics both depend on the
drifting text); the choice stays with the user. For OI-110 the gen0 part stays open as a likely cost of W4 on valid
text; whether the editor feels it (VS background GC, a much larger heap, and other short-lived garbage between
keystrokes, which explanation (2) above would let lower the cost) stays with Gate 1 criterion 2. Two probes would
narrow it: a valid-text `undo` mode with about 800 KB of untimed short-lived allocation per edit (separates (1) from
(2)), and a heap or promoted-bytes probe of W3 against W4 in the insert-undo chain (measures the W4 step).

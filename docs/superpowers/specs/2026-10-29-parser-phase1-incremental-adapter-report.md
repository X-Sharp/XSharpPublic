# Phase 1 IDE Integration, Incremental IDE Adapter (OI-125) — Criterion 2 Report

| | |
|---|---|
| **Spec** | `2026-10-28-parser-phase1-incremental-adapter-design.md` (decisions D1–D4, §6.4 report contents) |
| **Plan** | `../plans/2026-10-28-parser-phase1-incremental-adapter.md` (rulings P-1 to P-6, Tasks 1–14) |
| **Parent report** | `2026-10-27-parser-phase1-ide-integration-report.md` (increment 1, Gate 1 not met) |
| **Branch** | local `feature/parser-phase1-diff`; bench after B on `bfafcd2a9c` plus `920c242c01`; VS runs on `1f5a6704e0` (stage A and B) |
| **Evidence** | `phase1-evidence/adapter/` (`bench-before.json`, `bench-after-a.json`, `bench-after-b.json`, `facadewalk-repo-after-a.json`, `facadewalk-external-after-a.json`, `criterion2.json`, `walk-b.json`, `gc-on.json`, `gc-off.json`, `vs-runs.md`); increment 1 for comparison in `phase1-evidence/ide/` |
| **Open items** | OI-110, OI-125, OI-131, OI-132, OI-133, OI-138; new OI-140 to OI-144 |

## 1. Verdict

| Criterion | Part | Increment 1 | Now |
|---|---|---|---|
| 1 Equal lists | repo corpus (gate, seam) | PASS | **PASS** (gate PASS after every stage; seam 2,358 files, see §6) |
| 1 Equal lists | external VO code bases (I7) | open (OI-130) | open (OI-130); not rerun here |
| 2 Performance | (a) reparse p95 < 10 ms incl. GC | PASS, 0.99 ms | **PASS**, 0.96 ms |
| 2 Performance | (b) full parse not slower | FAIL, 21.2 s vs 11.0 s | **FAIL**, 17.4 s vs 9.8 s |
| 2 Performance | (c) whole step not slower (p95) | FAIL, 115.0 vs 101.9 ms | **PASS**, 104.7 vs 108.7 ms |

Gate 1 is still **not met**: criterion 2 (b) and criterion 1 external are open.

What this step achieved:
- The adapter is no longer the dominant cost of a keystroke. In VS its p50 fell from 32.8 to 2.4 ms and its p95 from 65.1
  to 19.1 ms (§4.2).
- Criterion 2 (c) now passes in VS, but with a thin margin (4.0 ms at p95). The old step's p95 itself moved from 101.9 to
  108.7 ms between the two measurements of the same code, so the margin lies inside run-to-run variation. The median is
  clearly better (42.7 against 64.1 ms).
- The gain is partly offset by a regression of the apply step on the new path (p50 14.1 to 34.7 ms), cause unknown
  (OI-140).
- The cold walk improved (sum 21.2 to 17.4 s) but cannot pass through the adapter alone (decision D1). The gap is
  recorded in OI-138.

## 2. Bench: before A, after A, after B (threshold decision D4)

`XsParserBaseline facadekeystroke` on net48, Release, pinned to the P-cores (mask 0xFFFF, EcoQoS opted out), insert-undo
chain, 5,000 timed inserts per document, bench default seed 20261009 (ruling R5: the same seed as `bench-before.json`, so
the files compare field by field). Files: `bench-before.json`, `bench-after-a.json`, `bench-after-b.json`.

**concat-vo (10,185 lines), adapter, ms:**

| | before | after A | after B |
|---|---:|---:|---:|
| p50 | 36.09 | 22.44 | **4.83** |
| p95 | 65.41 | **50.48** | **38.10** |
| mean | 39.39 | 25.35 | 8.68 |
| edits over 10 ms (of 5,000) | 5,000 | 5,000 | 753 |
| total step p95 | 68.30 | 54.02 | 43.12 |

**concat-core, adapter, ms:**

| | before | after A | after B |
|---|---:|---:|---:|
| p50 | 85.52 | 50.84 | 12.74 |
| p95 | 116.70 | 82.54 | 48.01 |

**Both documents together** (10,000 edits): adapter p50 76.19 → 46.45 → 9.70 ms; p95 111.44 → 78.03 → 44.67 ms.

**Threshold decision (D4).** After stage A the concat-vo adapter p95 was 50.48 ms, above the 10 ms threshold, so stage B
(member fragments) was built (ledger, Task 5). After B the p95 is still 38.10 ms (§2.2).

- The reparse is unchanged by both stages within noise (concat-vo p50 0.216 / 0.217 / 0.215 ms).
- Stage A: one `TreeScan` per tree instead of four trivia walks and up to three node walks. The output is
  byte-identical (hash guard `Corpus_MatchesRecordedHashes`, gate run).
- Stage B reuse (`bench-after-b.json`, concat-vo): 99.1% of the edits were incremental overall (9,912 of 10,000). A
  typical edit reuses 803 fragments and builds 3 (p95 4); 0 reuse fallbacks.

### 2.1 Stage A split (ledger, Task 5 probe)

A net9 probe (outside the repo, 900 timed inserts on concat-vo, p50 / p95 ms) split the adapter after A:

| part | p50 | p95 |
|---|---:|---:|
| `TreeScan.Of` | 3.64 | 23.39 |
| `EntityBuilder.Build` | 4.09 | 14.09 |
| `BlockBuilder.Build` | 1.84 | 8.74 |
| `PseudoEntityBuilder.Build` | 0.26 | 0.61 |
| `CommentsOf` | 0.17 | 0.31 |

`EntityBuilder` had the largest p50, so the token-scan fallback of spec §3.1.1 was not used. `TreeScan.Of` has the fattest
tail. These numbers are in the ledger only, not in an evidence file.

### 2.2 The stage B tail

After B the adapter is bimodal on concat-vo: p50 4.83 ms, but 753 of 5,000 edits above 10 ms (`bench-after-b.json`) and
498 above 30 ms (ledger, Task 9). It is not explained by the fragments built (p95 4) or by the position in the file.

**GC is not ruled out.** 123 of the 753 slow edits had a collection (ledger, Task 9), but the bench rows' `Gen0`/`Gen1`/`Gen2`
are `IdeUpdateStats.Gen*`, which `XsIdeDocument.Reparse` counts only around `WithChangedText`. A collection during the
adapter build is not counted anywhere, so these counts say nothing about GC in the adapter. A bimodal tail spread over the
whole file is what gen0/gen1 collections landing in the adapter would look like: stage B allocates a deep copy of every
fragment on every update and keeps the previous model alive in the fragment cache.

**Hypotheses, not probed.** The stage B path does not call the whole-file `TreeScan.Of` (it scans only the built fragments
and the root without its members), and `GetParseDiagnostics` costs 0.00 ms (spec §2.2), so the stage A probe numbers of
§2.1 do not apply here. What does run on every update over the whole file:
1. GC during the adapter (not measured, see above);
2. the deep copies, `MemberFragment.Shifted` of every fragment (about 800 on concat-vo, 1,800 on concat-core);
3. `EntityBuilder.ApplyFollowingEntityRule`: for every entity ended at its END line, LINQ `Any`/`Where` scans over all
   entities, skipped declarations and pseudo-entities, so quadratic in the file; a likely reason why concat-core (1,814
   fragments) costs 2.6 times concat-vo at p50;
4. `ApplyUsingEndRule`'s `FindToken` on the new tree;
5. the sort of the comments;
6. the line table of the new text (`tree.Text.Lines`, built on first use in the adapter).

The probe to run: a per-update split on the stage B build of `Walk.Members` with `Shifted`, `EntityBuilder.Join` with its
file rules, the block and pseudo-entity joins, `UnsupportedOf` and the comment sort, plus the GC collections counted around
the whole adapter build (in the bench around `Update`, or as an adapter-window GC count in `IdeUpdateStats`). It goes into
OI-141 (ruling R9).

The VS replay shows the same shape at lower values: adapter p50 2.4 ms, p95 19.1 ms (§4.2). The bench and VS now differ by
a factor of two at p95 (38.1 against 19.1 ms), where increment 1 had them close (67.3 against 65.1 ms). The reason is not
measured.

## 3. `facadewalk`: the cold side without VS

`XsParserBaseline facadewalk <folder>`: a full `XsIdeDocument.Parse` per `.prg` with the walker's options (Blocks off,
Locals off, Comments on, Unsupported off), one thread, net48, pinned. The walker has no document and so no fragment
cache; these runs are therefore the walker after stage A, which stage B does not change.

| ms | files | parse sum | parse p50 / p95 | adapter sum | adapter p50 / p95 | adapter sum / parse sum |
|---|---:|---:|---:|---:|---:|---:|
| repo `src` (no dialect) | 3,093 | 8,000.5 | 1.88 / 7.75 | 1,981.6 | 0.14 / 2.27 | 25% |
| external base A (VO) | 4,166 | 9,570.4 | 0.77 / 9.38 | 2,439.3 | 0.17 / 1.83 | 25% |

Files: `facadewalk-repo-after-a.json`, `facadewalk-external-after-a.json`. Their `"facade"` field was shortened by hand
to the file name `XSharp.Syntax.Ide.dll`; the child writes the full `Assembly.Location` there (the bench files keep the
repo path).

**Concat-vo against base A (spec §2.2).** The adapter as a share of the parse time:

| Measurement | Adapter / parse |
|---|---:|
| concat-vo, net9 probe before A (16.82 / 52.65 ms) | 32% |
| `facadewalk`, repo corpus, after A | 25% |
| `facadewalk`, base A, after A | 25% |
| VS cold walk of base A, increment 1 (9,686 / 10,450 ms) | 93% |
| VS cold walk of base A, now (6,879 / 8,762 ms) | 79% |

Reading:
- Single-threaded, base A is not special. Its adapter costs a quarter of the parse, as on the repo corpus and on
  concat-vo. The per-file work of the adapter does not explain the 79% in VS.
- In VS the parse sum is close to `facadewalk`'s (8.8 against 9.6 s), but the adapter sum is 2.8 times higher (6.9 against
  2.4 s).
- Differences between the two runs that could account for this, none measured: the walk runs on several threads in VS with
  concurrent GC; the VS runs had the parse log on, so the walker's `Unsupported` option was on there (it costs the pruned
  node walk of ruling P-2) and off in `facadewalk`; the VS adapter timing contains other VS load.
- Probe to run: `facadewalk` with `Unsupported` on, then on several threads. It goes into OI-138.

## 4. Criterion 2 in VS 2022

### 4.1 Setup (machine state; details in `vs-runs.md`)

- **Machine:** i7-12700, P-cores logical 0–15 (mask 0xFFFF), E-cores 16–19. Windows 11.
- **VS:** 2022 Professional 17.14.37531.7, experimental hive `17.0_1333e1baExp`, concurrent GC (VS default).
- **Build:** a real Release VSIX (OI-133 done, §8 and §9): Release builds of `XSharp.CodeAnalysis`, `XSharp.Syntax.Ide`,
  `XSharp.CodeModel` from `Artifacts\Shared\Release`, deployed in the hive.
- **Load check:** `vsrun.ps1` compared path, file version and time stamp of the three deployed assemblies with the build
  output before every run. All four runs (two replays, two cold walks): `ASSEMBLY CHECK PASSED`.

  | Assembly | FileVersion | LastWriteTimeUtc |
  |---|---|---|
  | `XSharp.Syntax.Ide.dll` | 0.0.0.0 | 2026-10-29 08:54:03 |
  | `XSharp.CodeAnalysis.dll` | 3.1.0.0 | 2026-10-29 08:53:42 |
  | `XSharp.CodeModel.dll` | 3.1.0.0 | 2026-10-29 08:54:11 |

- **Pinning:** `devenv` pinned to 0xFFFF and kept there by `vsguard.ps1` (re-pin every 500 ms, EcoQoS opt-out):

  | Run (2026-10-29) | Guard polls | Re-pins | Opt-out failures |
  |---|---:|---:|---:|
  | replay, option on, ETW (16:25–16:56) | 3,535 | 9 | 0 |
  | replay, option off, ETW (16:57–17:29) | 3,676 | 10 | 0 |
  | cold walk, option on | 342 | 0 | 0 |
  | cold walk, option off | 344 | 0 | 0 |

- **Document and edits:** `concat-vo.prg` in a VO project; 100 warm-up and 5,000 timed insert-undo pairs, seed 4711, each
  waiting for the parse of its version. Cold walk: the same copy of external base A as in increment 1, 180 s per side, the
  database marker forcing the rewalk.
- **Not controlled:** the user's own VS 18 instance was open throughout and idle. No run was voided. No Exp `devenv` was
  left, `EditorSettings.json` and the replay sources were hash-equal after the runs, and the repository was clean.

### 4.2 (a) Reparse and (c) whole step (`criterion2.json`)

ms over the 5,000 timed inserts. Increment 1 from `phase1-evidence/ide/criterion2.json`.

| | increment 1 p50 | now p50 | increment 1 p95 | now p95 | now max |
|---|---:|---:|---:|---:|---:|
| reparse (`WithChangedText`) | 0.26 | 0.25 | 0.99 | **0.96** | 155.6 |
| adapter (`Build` + comments) | 32.8 | **2.4** | 65.1 | **19.1** | 141.6 |
| converter | 3.0 | 2.8 | 4.2 | 5.0 | 121.7 |
| apply (`ApplyParseResult`) | 14.1 | **34.7** | 36.4 | **66.1** | 211.2 |
| **new step** | 54.5 | **42.7** | 115.0 | **104.7** | 217.2 |
| **old step** (`ParseBlocks`) | 64.1 | 64.1 | 101.9 | 108.7 | 405.3 |

- **(a) PASS.** 32 inserts saw a collection inside the reparse (increment 1: 17); their reparse is p50 69.1 / p95 151.3 /
  max 155.6 ms. At 0.64% of the edits they stay above the p95. 4,915 of 5,000 inserts were incremental; the other 85 are
  OI-134.
- **(c) PASS** at p95 by 4.0 ms and at p50 by 21.4 ms.
  - The adapter's gain is 30.5 ms at p50 and 46.0 ms at p95.
  - Apply grew by 20.6 ms at p50 and 29.6 ms at p95 in the same comparison. It is not part of the adapter, but it is part
    of the step and offsets about two thirds of the gain at both percentiles.
  - The old path's apply did not grow: its step p50 is the same as in increment 1 (64.1 ms).
  - The new step's max fell from 2,523 to 217 ms (increment 1 had one apply of 2,476 ms).
- **Reuse in VS:** `reused` per timed insert p50 803, p95 804, max 804 fragments; `built` p50 3, p95 4, max 806 (the
  first edit builds all). Reuse fallbacks 0.

### 4.3 The apply regression (OI-140)

Apply on the new path is 2.5 times its increment 1 value at p50. Facts:
- The adapter's output is byte-identical to increment 1's (hash guard), so the lists handed to apply did not change.
- The old path's apply did not move.
- The replay's log line splits only the adapter, converter and apply as one number. The three-part split exists only in
  the walker's log (§5). So the replay cannot say which part grew.

The cause is not known. One candidate is GC: apply is wall time on a thread that GC pauses, the ON run's whole-process
pause median is 28.4 ms against 16.2 ms in increment 1's ON run (§7), and the fragment cache keeps a second model per buffer
alive. Probes, among them the ETW pauses counted inside the apply window, are in OI-140.

## 5. (b) Cold walk (`walk-b.json`)

4,167 files on both sides, 64 project walks on each side, 0 fallbacks, 0 Unsupported lines.

| ms per file, 4,167 files | sum | median | p95 |
|---|---:|---:|---:|
| new: parse + adapter + converter | **17,418** | **0.71** | 9.70 |
| — parse | 8,762 | 0.33 | 4.97 |
| — adapter | 6,879 | 0.30 | 3.31 |
| — converter | 1,776 | 0.05 | 0.33 |
| old: lex + XsParser | **9,788** | **0.53** | 5.47 |
| — lex | 6,206 | 0.29 | 3.62 |
| — XsParser | 3,582 | 0.21 | 1.49 |

Wall time of the per-file lines: 19.6 s on, 16.8 s off (increment 1: 23.7 s and 17.9 s).

**(b) FAIL.** The gap in numbers (into OI-138):

| | increment 1 | now |
|---|---:|---:|
| new sum | 21,242 ms | 17,418 ms |
| old sum | 11,010 ms | 9,788 ms |
| gap | +10,232 ms (1.93 times) | **+7,630 ms (1.78 times)** |
| median, new / old | 0.98 / 0.60 ms | 0.71 / 0.53 ms |
| adapter sum | 9,686 ms | 6,879 ms |

- Parse plus converter alone are 10,539 ms, above the old 9,788 ms before any adapter time. Even a free adapter would not
  pass (decision D1 holds).
- At the median, parse 0.33 plus converter 0.05 ms leave the adapter 0.14 ms to match the old 0.53 ms; the adapter's median
  is 0.30 ms.
- The old side moved by −11% between increment 1 and now (11.0 to 9.8 s) with the same code path. Sums of different VS
  runs are comparable to about 10% only.
- The walk runs on several threads: sums are CPU time, not wall time.

### 5.1 The apply breakdown (OI-132)

The walker's log line now splits apply into `SetTypes`, `SaveToDatabase` and `NotifyClients` (`31117a1ebe`).

| ms, sum over 4,167 files | new | old | difference |
|---|---:|---:|---:|
| apply | 48,544 | 42,036 | +6,509 |
| — `SetTypes` | 839 | 459 | +380 |
| — `SaveToDatabase` | 47,700 | 41,570 | +6,130 |
| — `NotifyClients` | 0.1 | 0.1 | 0 |

- `SaveToDatabase` is 98% of apply on the new side and 99% on the old side. It is the database write, not the adapter's
  output, that dominates in both.
- Medians are equal (apply 4.80 against 4.85 ms). The difference is in the tail (p95 39.6 against 32.3 ms).
- Increment 1's gap was 14.8 s (61.8 against 46.9 s); it is 6.5 s now. Sums vary by about 10% between runs (§5), so the
  remaining gap is not much larger than the noise.
- The data does not show that the adapter's output causes the tail, so **OI-132 stays open** (decision D2). Which files
  and what in the lists cost more in `SaveToDatabase` is not found.

## 6. Counts

| | Value |
|---|---|
| Replay ON: fallbacks / reuse fallbacks / `AlreadyCurrent` | 0 / 0 / 0 |
| Replay: inserts missing or timed out | 0 |
| Replay: incremental inserts | 4,915 of 5,000 |
| Cold walk: fallbacks / Unsupported lines | 0 / 0 |
| Gate run (repo corpus), after stages A and B and after the final-review fix batch | PASS, `baseline.tsv` unchanged |
| Seam check, repo corpus (2,358 files) | `on` equals the facade JSON 2,358; `off` equals the old dump 2,350 (8 = OI-128); fallbacks 0 |
| Seam: locals differ on/off | 205 files (increment 1: 204; unexplained, OI-144) |
| Test suite | 10,736 of 10,736 green at the end of stage B (baseline 10,703); 10,738 of 10,738 after the final-review fix batch (2 new tests) |
| Output guard `Corpus_MatchesRecordedHashes` | green after A and B and after the fix batch |
| Fragment path equals stage A (Task 7) | 4,716 corpus builds and 128 fixture builds |
| `VerifyReuse` over a 10,200-update chain (Task 8) | 10,029 fragment-path updates, 171 full; 7,967,755 fragments reused, 115,529 built; 0 crashes, 0 fallbacks |

**Unsupported regions in the replay.** The walker logged `New parser: N unsupported regions` on 1,541 of its parses of
the replay document (N = 1 on 1,461 of them, up to 44). These are the opaque UDC statement regions of the document, not
failures. No `new parser fallback` line was written.

**Not exercised:** the `AlreadyCurrent` path of OI-131 never ran in a replay, because a replay parses each version once. It
has no automated test. A scripted short replay and a 300-version smoke (Task 10) showed one `new parser` timing line per
version and 0 missing, timeouts or fallbacks.

## 7. ETW comparison of ON and OFF (OI-110)

Both replays were recorded with `logman` (provider `Microsoft-Windows-DotNETRuntime`, keyword GC, level 4) and decoded with
`tracerpt`. A pause is `SuspendEEStart` to `RestartEEStop` of the run's `devenv`. Files: `gc-on.json`, `gc-off.json`.

| Whole process, 5,000 timed inserts | pauses | p50 ms | p95 ms | max ms | gen0 | gen1 | gen2 | collections |
|---|---:|---:|---:|---:|---:|---:|---:|---:|
| option on | 6,377 | 28.4 | 105.2 | 150.2 | 1,283 | 2,088 | 1,551 | 4,922 |
| option off | 8,873 | 9.5 | 61.5 | 124.3 | 841 | 2,493 | 2,815 | 6,149 |
| increment 1, on (`ide/gc-crosscheck.json`) | 5,718 | 16.2 | 105.9 | 192.8 | 722 | 1,590 | 1,734 | 4,046 |

**Comparable:** the run totals above.
- With the option on the process has fewer pauses (6,377 against 8,873) and fewer collections, in particular far fewer gen2
  (1,551 against 2,815).
- Its pauses are longer: median 28.4 against 9.5 ms, p95 105.2 against 61.5 ms.
- Why the two runs differ this way is not measured. The pause count and length of a whole VS process also depend on what
  else VS did in the run.
- The earlier increment 1 ON run had 4,046 collections; this one has 4,922. The runs differ in build and time of day.

**Not comparable: the per-insert counts.**
- The ON log has a reparse window and GC counters; `gccross.py` takes the window `[t − total, t − total + reparse]` from
  the `new parser` line.
- The OFF log has neither. `gccross.py --old` takes the `old parser v=N step=S` line and the whole step `[t − S, t]` as
  the window, and counts no edit as logged. Both modes count the run totals from the first window's start to the last
  window's end.
- Both files were regenerated with the committed script from the retained ETW CSVs and logs (fix batch of the final
  review): `gc-on.json` and `gc-off.json` came out byte-identical to the files of Task 13, which `gc-off.json` had then
  taken from an uncommitted scratch copy with the same pattern and window.
- So the per-insert numbers use different windows and must not be compared: ON 440 inserts with a pause in the reparse
  window and 32 log GC edits (28 matched by an ETW pause, 4 outside the 2 ms tolerance); OFF 627 inserts with a pause in
  the step window, 0 log GC edits.

**The reparse GC edits:** the 32 logged ones have a reparse of p50 69.1 ms (increment 1: 58.3 ms) and a pause per edit of
p50 62.9 ms, max 131.3 ms. They stay at 0.64% of the inserts, below the p95, so criterion 2 (a) stands.

## 8. Deviations from the plan

Each one has a ruling or note in the ledger.
- **Seed of the bench:** the keystroke runs kept the bench default 20261009, not 4711, so `bench-before.json` and the
  later files compare field by field (R5). The VS replays use 4711.
- **Release build (OI-133):** `buildcompiler.cmd` cannot be used on this machine (it looks for VS 2022 Enterprise only). A
  plain Release build of `compiler.slnx`, `XSharpSyntax.slnx`, `CodeModel.xsproj` and `ProjectPackage2022.csproj` gave a
  Release VSIX; the Release configuration does not deploy, so the DLLs were copied into the hive. The procedure is in
  OI-133.
- **Hand typing replaced by a replay (R10):** Task 10's "type about 20 characters" was done with `vsrun.ps1 -ReplayEdits`.
- **Unsupported per fragment (P-3):** the diagnostics regions are computed for the whole tree on every update; only the
  opaque UDC statements are kept per fragment. The output is the same as the spec's.
- **Leaf fragments (Task 7):** enum and VO struct are leaf fragments; the walk descends into all containers. This
  differs from spec §3.3 (OI-143).
- **Run script:** `vsrun.ps1` (outside the repo) now closes the Exp instance without a save prompt (R11), checks the
  deployed assemblies, and restores the live `EditorSettings.json` from a snapshot taken at the start of the run.
  Before that fix, it restored a stale backup over the live file once (corrected before any run).
- **Position placeholders (Task 8):** token-less nodes carry a placeholder span (start 0, stop −1, line 0). `IdePositions`
  leaves such offsets and line 0 unshifted, and fragments built on line 0 are reused only on line 0.
- **Text in front of a member (final review M-2, ruling R17):** a fragment is reused only when the text from the line
  start to the member is white space in the old and in the new text, not just at the same column. A member after a `;`
  on the previous member's line is therefore always rebuilt; indented members keep their reuse.

## 9. Open items

- **OI-125:** the adapter part is done: stage A and stage B built, criterion 2 (a) and (c) pass in VS. Still open: criterion
  2 (b) (OI-138), the stage B keystroke tail (OI-141), and the apply regression (OI-140).
- **OI-131:** the new path is done (`AlreadyCurrent`); the old path stays (OI-139).
- **OI-132:** breakdown recorded (§5.1); stays open.
- **OI-133:** done in Task 12; procedure in the item.
- **OI-110:** ETW comparison added (§7).
- **OI-138:** the 2 (b) gap with the new numbers (§5), and the probe of §3.
- **New items:**
  - OI-140: apply on the new path 2.5 times slower than in increment 1 (replay);
  - OI-141: stage B keystroke tail;
  - OI-142: `MemberFragment.AtTextEnd` and the fragment-cache validity key are untested until OI-134;
  - OI-143: spec §3.3 text differs from the implementation (leaf fragments, walk through all containers);
  - OI-144: locals on/off differ in 205 files, increment 1 had 204.
- **Not an item here:** the reviewers' minor findings of Tasks 1–11 went to the final review of the step; its fix batch
  fixed those it marked "fix now" (among them the `gccross.py` OFF mode of §7), and the others may stay.

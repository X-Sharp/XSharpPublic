# Phase 1 IDE Integration, Increment 1 — Gate 1 Report

| | |
|---|---|
| **Spec** | `2026-10-26-parser-phase1-ide-integration-design.md` (decisions I1–I7, §6 verification) |
| **Plan** | `../plans/2026-10-26-parser-phase1-ide-integration.md` (rulings R-1 to R-7, Tasks 1–11) |
| **Branch** | local `feature/parser-phase1-diff`; code measured on `6821773377` plus the walker timing of this report's commit |
| **Evidence** | `phase1-evidence/ide/` (`external-counts.md` of Task 7; `vs-runs.md`, `criterion2.json`, `smoke50.json`, `walk-b.json` + `walkstats.py`, `gc-replay.json`, `gc-crosscheck.json` + `gccross.py` of Task 11) |
| **Open items** | OI-033, OI-110, OI-125, OI-130; new OI-131 to OI-137 |

## 1. Verdict

| Criterion | Part | Result |
|---|---|---|
| 1 Equal lists | repo corpus (gate, seam) | **PASS** |
| 1 Equal lists | external VO code bases (I7) | **open** — mismatches without an `xsparser:*` cause remain (OI-130); Unsupported 0, crashes 0 |
| 2 Performance | (a) reparse p95 < 10 ms incl. GC | **PASS** — 0.99 ms |
| 2 Performance | (b) full parse not slower | **FAIL** — sum 21.2 s vs 11.0 s, median 0.98 vs 0.60 ms per file |
| 2 Performance | (c) whole step not slower (p95) | **FAIL** — 115.0 ms vs 101.9 ms (median 54.5 vs 64.1 ms) |

Gate 1 is **not met**. The increment works in the editor (§5: every checklist item passes, 0 fallbacks in all runs), and
the reparse itself is fast: 1 ms at p95 on a 10,000-line VO document. Two costs miss the bar:
- the IDE adapter rebuilds the whole file's lists on every update (OI-125): p95 65 ms per keystroke;
- on a cold walk it costs as much as the parse itself.

Both (b) and (c) point at the adapter. OI-125 was conditional on exactly this result and is now triggered.

## 2. Criterion 1: equal lists

### 2.1 Repo corpus (Task 11 Step 1, head `6821773377`, old side rebuilt)

- **Gate run:** PASS.
  - 1,620 mismatches; baseline new 0, changed 0.
  - In-scope U 0, M other than `xsparser:*` 0, V 0.
  - Oracle C1: 1 disagreement, the same as before. Harness exit 0.
- **Seam check** (`XsParserBaseline seam`, 2,358 files):
  - `on` equals the facade's JSON: 2,358 (3a).
  - `off` equals the old dump: 2,350. The 8 others are the dump's TEXT-block artifact (OI-128), the same files as in
    Task 6.
  - Usings, comment tasks, include files and type list are equal on every file without a JSON difference (R-5).
  - `ParseLocals` locals differ in 204 files, all known: the locals shift and the gate's own Locals diffs (Task 6 ruling).
  - Fallbacks 0.

### 2.2 External VO code bases (Task 7, unchanged since)

No parser, adapter or converter file changed after Task 7, so the counts of `phase1-evidence/ide/external-counts.md`
stand:

| | Base A | Base B |
|---|---:|---:|
| Files | 4,143 | 45,617 |
| Crash / Unsupported | 0 / 0 | 0 / 0 |
| Mismatches without an `xsparser:*` cause | 378 | 825 |

Condition I7 is not met for these mismatches. By the user's decision of 2026-10-26, criterion 1 external stays open until
the cause rules of **OI-130** exist. The kinds are synthetic and listed there:
- blocks XsParser leaves open;
- locals of a member that crosses `#else`;
- types after multi-line initializers.

The base B seam check is part of OI-130.

## 3. Criterion 2: performance in VS 2022

### 3.1 Setup (machine state)

- **Machine:** i7-12700, P-cores logical 0–15.
- **VS:** 2022 Professional 17.14.37531.7, experimental hive `17.0_1333e1baExp`.
- **Pinning:** `devenv` pinned to 0xFFFF and opted out of EcoQoS by a guard that re-pins every 500 ms. The guard made 10
  corrections in each 33-minute replay and 0 in the walks; opt-out failures 0.
- **Build:**
  - Timed path in Release: `XSharp.CodeAnalysis`, `XSharp.Syntax.Ide`, `XSharp.CodeModel`, `XSharp.LanguageService2022`.
  - A Release VSIX does not build in this worktree (no Release compiler build, OI-133). The package was therefore built
    Release against the Debug compiler artifacts (`XSharp.VSParser` 3.1.0.0, the GAC version) and copied over the Exp
    deploy.
- **Loaded from the Exp extension folder** (load-check line of the run): `XSharp.Syntax.Ide.dll` 0.0.0.0 and
  `XSharp.CodeAnalysis.dll` 3.1.0.0.
- **Document and edits:** the bench's `concat-vo.prg` (10,185 lines) in a VO project; 5,000 timed insert-undo pairs and
  100 warm-up pairs, seed 4711 (`--write-keystroke-docs`). The replay waits for each version's parse.
- **Runs:**
  - ON 07:46–08:17 and OFF 08:27–09:00 on 2026-10-27.
  - The user's own VS 18 instance started at 08:16 and overlapped the last ~80 s of the ON run; it was idle afterwards.

### 3.2 (a) Reparse and (c) whole step (`--analyze-vs-log`, `criterion2.json`)

| ms, 5,000 timed inserts | p50 | p95 | max |
|---|---:|---:|---:|
| reparse (`WithChangedText`) | 0.26 | **0.99** | 94.9 |
| adapter (`XsIdeAdapter.Build` + comments) | 32.8 | 65.1 | 189.6 |
| converter (`IdeModelConverter`) | 3.0 | 4.2 | 144.6 |
| apply (`ApplyParseResult`: types, DB, clients) | 14.1 | 36.4 | 2,476 |
| **new step** (total) | **54.5** | **115.0** | 2,523 |
| **old step** (`ParseBlocks` = XsParser + apply) | **64.1** | **101.9** | 328 |

- **(a) PASS.**
  - 17 inserts saw a collection inside the reparse; their reparse is p50 58.3 / p95 94.9 ms. At 0.34% of the edits they
    stay above the p95 (OI-110, §4).
  - 4,915 of 5,000 inserts were incremental. 85 were full reparses (`LastParseWasIncremental` false), e.g. an insert
    near the end of the file (OI-134).
- **(c) FAIL** at p95; the median is better than the old path's.
  - The new p95 is mostly the adapter (65 ms) plus apply (36 ms).
  - The adapter walks the whole tree on every update, as the bench measured before (Task 4: adapter p95 67.3 ms on
    concat-vo, net48 Release; checkpoint R-7).
  - The old step contains its own apply, so apply is in both columns.
- **Parses per version:** in both replays each version was parsed once. While typing by hand, though, the classifier
  parses each version twice (`LexAsync` and `Parse` both start `ParseAsync`). The new path then repeats convert and apply
  on the same result (OI-131). The analysis counts the first parse of a version (Task 10 ruling).

### 3.3 (b) Cold walk (`walk-b.json`)

Setup:
- The copy of external base A was opened once with the option on and once with it off; each time the database marker
  forced a full rewalk.
- The walker logs one timing line per file (added in this report's commit: `walk new parse= adapter= convert= apply=` and
  `walk old lex= parse= apply=`).
- 4,167 files were walked on both sides, with 0 fallbacks and 0 Unsupported.

| ms per file, 4,167 files | sum | median | p95 |
|---|---:|---:|---:|
| new: parse + adapter + converter | **21,242** | **0.98** | 13.5 |
| — parse | 10,450 | 0.38 | 5.8 |
| — adapter | 9,686 | 0.50 | 6.4 |
| — converter | 1,106 | 0.06 | 0.4 |
| old: lex + XsParser | **11,010** | **0.60** | 5.9 |
| — lex | 6,746 | 0.33 | 4.0 |
| — XsParser | 4,264 | 0.24 | 1.7 |
| apply, new / old (not part of (b)) | 61,773 / 46,929 | 5.36 / 6.25 | 62.1 / 37.0 |

- **(b) FAIL.** The full parse alone is about as fast as lex + XsParser (10.5 s against 11.0 s). The adapter adds as much
  again.
- The walk runs on several threads, so the sums are CPU time, not wall time. Wall time was 23.7 s on and 17.9 s off.
- The new side's apply sums higher at a lower median; its long tail is not explained yet (OI-132).

## 4. GC cross-check (Task 11 Step 4)

**Recording:**
- One more replay with the option on (09:05–09:37, same setup, guard 10 re-pins).
- Recorded with ETW: provider `Microsoft-Windows-DotNETRuntime`, keyword GC, level 4, through `logman`; decoded with
  `tracerpt`. PerfView is not installed; GCStats reads the same events.
- A pause is `SuspendEEStart` → `RestartEEStop` of `devenv`.
- Each timed insert's reparse window is taken from its log line (end of the step minus `total`, plus `reparse`).
- Matching uses a ±2 ms tolerance, because the log has millisecond stamps.
- Script `gccross.py`, result `gc-crosscheck.json` (counts only).

**This run's own analysis:**
- Reparse p95 0.98 ms, step p95 113.2 ms.
- 23 GC edits; their reparse is p50 32.1 / p95 130.1 / max 146.4 ms.

**Cross-check:**
- **The log's GC edits are real pauses.** Every one of the 23 inserts whose collection counters moved during the reparse has
  an ETW pause in its window (23 of 23).
  - The pause is most of the reparse time on the long ones, e.g. 97 of 124 ms, 119 of 146 ms, 89 of 90 ms.
  - On the short ones (reparse 25–28 ms) the pause is under 3 ms.
  - Pause per GC edit: p50 18.1, max 119.4 ms.
  - So the spec's reading of GC cost from the reparse time of the GC edits (§6.2 (a)) holds in VS, and the verdict (a)
    stands: the GC edits are 0.46% of the inserts, below the p95.
- **The whole process pauses much more often than the reparse sees.** Over the run `devenv` had:
  - 5,718 pauses: p50 16.2, p95 105.9, max 192.8 ms;
  - 4,046 collections: gen0 722, gen1 1,590, gen2 1,734.
  - 274 timed inserts have some pause inside their window within the tolerance. The 251 without a counter change are
    suspensions that are not a collection of their own, or tolerance hits.
  - Most pauses fall outside the reparse, in the adapter, converter, apply and the rest of VS. They are part of the step
    time of (c), not of (a).
  - The runtime reports `CONCURRENT_GC | SERVER_GC` for `devenv`.
  - This run has no option-off ETW recording, so how much of the gen2 rate the new path adds is not measured. It goes to
    OI-110 with the adapter's allocation (OI-125).

## 5. Editor checks (Tasks 8–10)

**Task 9 checklist:** done visually by the user on 2026-10-26 in VS 2022 Exp, option on, `Replay.sln`. Every item passed:
- outlining;
- keyword matching (IF/ELSEIF/ELSE/ENDIF, FOR/NEXT, DO CASE/ENDCASE, TRY/END TRY);
- navigation bar (functions under "(Global Scope)", as on the XsParser file);
- completion of locals;
- GotoDefinition, including after lines were inserted above the target;
- the Task List entry from a comment;
- typing (`incremental=True`);
- Replace All;
- the fallback on a `.forcefail.` file: one log line; outlining and navigation bar keep working on XsParser;
- a FoxPro file stays on XsParser.

**Task 8:**
- Unticking the option in a session started with it on shows the restart warning.
- Off/on/off rebuilds are correct: `Db_Parser` holds XsParser, then XsSyntax, then XsParser. The type and member counts
  equal XsParser's except 3 members out of 73,871 (Task 8 Step 3).

**Task 10:** the 50-edit smoke gives 50 timed inserts, 0 missing and 0 timeouts.

**Fallback and Unsupported counts:**

| | Fallbacks | Unsupported |
|---|---:|---:|
| ON replay | 0 | 0 |
| Cold walk (on) | 0 | 0 |
| Seam over the repo corpus | 0 | 0 |
| External bases, crashes (Task 7) | 0 | 0 |

## 6. Deviations from the plan

Each one has a ruling in the ledger. The plan's checkbox order was kept.
- **ForceNewParserFailure in VS:** the plan's fallback check needed the hook in VS. The environment variable
  `XSHARP_FORCE_NEW_PARSER_FAILURE=1` now switches it on (`272087fa4d`), in the same way as `XSHARP_REPLAY_EDITS`.
- **Release:** the plan's Release VSIX does not build here (OI-133). See §3.1 for the Release mix that was measured
  instead.
- **PerfView** is not installed. The same ETW provider and keyword (`Microsoft-Windows-DotNETRuntime`, GC) was recorded
  with `logman` and decoded with `tracerpt`.
- **Log analysis:** it now takes the first parse line of a version (`6821773377`).
- **Replay done line:** it reads `edits=10200` because it counts warm-up and undo edits. The analysis counts the 5,000
  timed inserts.
- **Measurement hygiene** (OI-135):
  - The Exp hive held a foreign deploy, which voided one smoke attempt.
  - A replay ends with an edited buffer. The forced close left an AutoRecover copy, which blocked two later starts at
    "Recovered Files". The run script now removes its own `BackupFiles\Replay` before and after each run.

## 7. Final review (after the measurements)

A fresh review of the whole branch (`2d917caf70..43ce325f8a`) found two Critical and four Important defects. All are fixed
in one pass, `f8932d340e` and `41d0fb808b`; the suite is 10,698/10,698.

- **Implied locals (Critical).** With the new parser every `VAR` local reached the code model without XsParser's
  `ImpliedKind` and with its expression as one token. The language service then could not resolve their type: no member
  completion, QuickInfo or GotoDefinition on `VAR x := Foo{}`, `FOREACH VAR`, `FOR VAR`, `IS T VAR`, `OUT VAR`.
  - The Task 9 checklist tested completion of local names, not members of an implied local. The round trip and the seam
    compare the JSON contract, which carries neither property.
  - Fixed: the adapter sets the kind, and the converter lexes the expression as XsParser met it.
  - The seam now judges the implied kinds of every local where the locals are equal. On the repo corpus 0 differ.
  - It reports the expression token types: 5 files differ (OI-137).
- **UI deadlock (Critical).** The editor path held its per-buffer gate across the side effects, whose clients switch to
  the UI thread. A `Parse()` on the UI thread waiting on the gate could hang VS. Only the document update runs under the
  gate now.
- **Important:**
  - a version superseded while waiting is skipped instead of overwriting the newer model;
  - conversion or apply failures fall back to XsParser;
  - the fallback log entry carries its cause;
  - with the option off nothing loads `XSharp.Syntax.Ide`, and the VS 2019 VSIX lists it.
- **Verification:** the VS-layer fixes have no unit test here. They were verified by both builds and a 50-edit VS smoke on
  the fixed path: 50 inserts, 0 missing, 0 fallbacks.
- **Not re-measured:** the numbers of §3 were measured before these fixes. The converter now lexes each implied local's
  expression on the `ParseLocals` path (completion), not in `ParseAsync`, so §3.2 is unaffected. The gate change makes the
  step shorter under contention, not longer.
- **Deferred:** the review's minor findings are OI-137.

## 8. Open items

- **OI-033:** increment 1 implemented. Gate 1 is not met (§1), so the item stays open.
- **OI-110:** VS GC numbers in §3.2 and §4.
- **OI-125:** condition met; the next step for criterion 2.
- **OI-130:** criterion 1 external.
- **New items:**
  - OI-131: double `ParseAsync`;
  - OI-132: walker apply tail;
  - OI-133: Release VSIX build;
  - OI-134: full reparses on an insert near the end of the file;
  - OI-135: measurement hygiene of the shared Exp hive;
  - OI-136: the primary-constructor member XsParser adds;
  - OI-137: the deferred minors of the final review (§7).

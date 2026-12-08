# Phase 1 Diff Run 2: Key-Set Baseline, b-nx Allowlisted, Causes, Parallel Runner

| | |
|---|---|
| **Status** | Second committed report of the differential runner (phase 1, step 1, Task 12) |
| **Date** | 2026-10-13 (final runs 2026-10-13 21:36–21:53) |
| **Spec** | `2026-10-13-parser-phase1-regression-guard-design.md` (§7 report contents, §8 done criteria) |
| **Basis** | report 1, `2026-10-12-parser-phase1-diff-report-1.md` (cited as R1) |
| **Branch** | `feature/parser-phase1-diff`, measured commit `2c4d9400c8` (working tree clean during the runs) |
| **Corpus** | Core/VO, 2,358 files (1,227 CompilerTests + 1,131 Runtime), unchanged since R1 |
| **Old side** | `Artifacts\Shared\Debug\XSharp.VSParser.dll` (2026-10-13 15:42:15) and `XSharp.CodeModel.dll` (15:42:16), built from this branch (`BuildOldSide`, Task 0); no XsParser change since R1 |
| **Evidence** | `phase1-evidence/diff-run-2/`: `report.json.gz` (all diffs of the final default-thread run, gzipped, ruling R27), `report.md` of the same run, `self-check.md` |

## 1. Result

**The runner is now a regression guard. The final run against the committed key-set baseline exits 0 with zero crashes; every new mismatch, changed value or growing unsupported construct would fail it.**

| Final run (`2c4d9400c8`, allowlist of 69 entries, baseline of 12,105 `M` lines) | Diffs | R1 |
|---|---:|---:|
| Crash | 0 | 0 |
| Unsupported (grammar gaps of the new parser) | 79,276 | 79,276 |
| Allowlisted (XsParser quirks) | 48,460 | 45,395 |
| Mismatch (all `known` in the baseline) | 12,105 | 15,170 |

- **Baseline instead of ratchet** (§3): `baseline.tsv` holds one line per mismatch identity (path, area, rule, key, field, with old/new values), one hash per file and one count per unsupported construct and file; since the final-review fix also one `A` line per diff allowlisted by a `when` entry, so that those 3,065 diffs stay value-guarded (§3.1). The case the ratchet missed, one fix plus one new mismatch, now exits 1 (test `Run_FixPlusNew_ExitsOne`). The migration reproduced the ratchet exactly: 15,170 `M` lines, `U` counts summing to 79,276.
- **b-nx allowlisted** (§6): 36 new allowlist entries (33–68) with `when` conditions on the old element allowlist 3,065 diffs; 3,062 of them are confirmed by the quirk's formula. The XsParser bugs left in the baseline drop from R1's 3,170 to **183**, each with a stated reason (§6.3).
- **Causes in every report** (§5): every Mismatch gets one cause; `report.md` has the table "Mismatches by cause" and "New since baseline by cause". Against R1 at the same 15,170 mismatches the groups agree within a few hundred diffs, each difference explained.
- **Parallel runner** (§7): the green-node cache bug (R1 §7 item 10) is fixed and proven by a deterministic test; the new side parses on all cores. `--threads 1` and the default 20 threads give byte-identical diffs and `new\` dumps on the full corpus (466.0 s vs 388.4 s).
- **Self-check**: 0 differences over 2,358 files (156.5 s).

### Done criteria (spec §8)

| # | Criterion | Status | Evidence |
|---|---|---|---|
| 1 | A corpus run against the committed baseline exits 0, with no crash | met | `final-tn` and `final-t1`: exit 0, crashes 0 (old 0, new 0, comparer 0); baseline new 0, changed 0, unsupported+ 0, fixed 0, stale 0 (`diff-run-2/report.md`, header and "Baseline") |
| 2 | The test "one fix plus one new mismatch exits 1" passes | met | `DiffRunTests.Run_FixPlusNew_ExitsOne` (Task 4), green in the final suite run |
| 3 | b-nx diffs in the baseline clearly below R1's 3,170; every remaining one has a stated reason | met | 183 (§6.3, one row per class with its reason); cause `xsparser:*` 3,041 → 90 |
| 4 | Every `report.md` has the per-cause numbers | met | "## Mismatches by cause" in `diff-run-2/report.md` (8 causes, shares, three largest classes); the self-check report has the section too ("None.") |
| 5 | Stress test passes; the runner parses in parallel; `--threads 1` and `--threads n` identical on the full corpus | met | `ConcurrencyTests.Parse_ParallelCorpusAndCuts_NoAssertAndSameTrees` green; `jq -c .diffs report.json` MD5 `502a54c9bda8770053c94a557d509bef` for both runs (and for Task 11's plain run), `diff -rq new\` empty (§7) |
| 6 | All tests pass; README and report 2 updated | met | `dotnet test Artifacts\bin\XSharpSyntax.Tests\Debug\net9.0\XSharp.Syntax.Tests.dll`: 8,805 passed, 0 failed, 0 skipped (3 m 31 s); after the final-review fix (§3.1) 8,825 passed, 0 failed, 0 skipped (3 m 47 s); runner README checked (§10); this report |

## 2. Runs

Commands, from the repository root (build: `src\Compiler\src\Compiler\XSharpSyntax.Diff\README.md`; the runner was rebuilt with `Build` before the final runs, the old side was not rebuilt):

```
Artifacts\bin\XSharpSyntax.Diff\Debug\net9.0\XSharp.Syntax.Diff.exe --self-check --out <scratch>\final-self
Artifacts\bin\XSharpSyntax.Diff\Debug\net9.0\XSharp.Syntax.Diff.exe --out <scratch>\final-tn
Artifacts\bin\XSharpSyntax.Diff\Debug\net9.0\XSharp.Syntax.Diff.exe --threads 1 --out <scratch>\final-t1
```

Runs of this step (wall time as printed by the runner; old side = the one `XsParserBaseline dump` process, new side = parse, adapter, comparison, attribution):

| Run | State | Threads | Unsupported | Allowlisted | Mismatch | Exit | Wall | Old side | New side |
|---|---|---:|---:|---:|---:|---:|---:|---:|---:|
| reference (Task 0) | `8ee094d408`, ratchet | 1 | 79,276 | 45,395 | 15,170 | 0 | 519.7 s | | |
| migrate (Task 5) | `--update-baseline`, no baseline file | 1 | 79,276 | 45,395 | 15,170 | 0 | 477.1 s | | |
| migrate2 (Task 5) | plain, against the new baseline | 1 | 79,276 | 45,395 | 15,170 | 0 | 479.0 s | | |
| task6 | cache fix `c590eef192` | 1 | 79,276 | 45,395 | 15,170 | 0 | 472.0 s | | |
| task7-t1 / task7-tn | parallel runner `02d335b5f0` | 1 / 20 | 79,276 | 45,395 | 15,170 | 0 | 471.1 / 378.7 s | 150.4 / 148.6 s | 320.1 / 229.7 s |
| task10b | causes `19d71ba836` | 20 | 79,276 | 45,395 | 15,170 | 0 | 372.6 s | | |
| task11-final | entries 33–68, `--update-baseline` | 20 | 79,276 | 48,460 | 12,105 | 0 | 373.3 s | | |
| task11-plain | same, plain | 20 | 79,276 | 48,460 | 12,105 | 0 | 392.4 s | 147.8 s | 244.2 s |
| **final-self** | **`2c4d9400c8`, `--self-check`** | 20 | 0 | 0 | 0 | 0 | 156.5 s | 153.9 s | 2.4 s |
| **final-tn (the evidence)** | **`2c4d9400c8`, plain** | **20** | **79,276** | **48,460** | **12,105** | **0** | **388.4 s** | 151.7 s | 236.3 s |
| **final-t1** | **`2c4d9400c8`, `--threads 1`** | **1** | **79,276** | **48,460** | **12,105** | **0** | **466.0 s** | 151.8 s | 313.7 s |
| final-fix-pre | final-review fix (A lines), plain, old baseline | 20 | 79,276 | 48,460 | 12,105 | 1 (3,065 `A` new) | 410.1 s | | |
| final-fix-migrate | same, `--update-baseline --accept "**"` | 20 | 79,276 | 48,460 | 12,105 | 0 | 373.4 s | | |
| final-fix-plain | same, plain, against the migrated baseline | 20 | 79,276 | 48,460 | 12,105 | 0 | 379.8 s | | |

Every run of the table had 0 crashes, and every plain run had baseline new 0, changed 0, unsupported+ 0, fixed 0 and stale 0 (`final-fix-pre`: for the `M` lines; its 3,065 frozen diffs were new because the old baseline had no `A` lines, §3.1). The classification did not change between the migration and Task 11: Tasks 6–10 changed no diff (only `cause` was added). The self-check lists all 69 entries as unused, which is expected (no diffs).

## 3. Migration: ratchet to key-set baseline

`ratchet.json` (`maxMismatches` 15,170) and `Ratchet.cs` are gone; `baseline.tsv` replaces them (spec §2). The first `--update-baseline` run (commit `a4ec4cefb7`; no change to the new parser or the adapter since R1's `a411ea6668`) wrote:

| Line type | Count | Spec §2.6 |
|---|---:|---|
| `F` (path, SHA-256 of the LF-normalised text) | 2,358 | one per corpus file |
| `M` (one Mismatch identity each) | 15,170 | 15,170, the old ratchet: exact |
| `U` (file, construct, count) | 4,708 lines, counts summing to 79,276 | 79,276: exact |

Header `# xsharp-syntax-diff baseline v1`, UTF-8 without BOM, LF, lines sorted ordinally. A plain run against it (migrate2) gave all six results 0. After the triage (§6) the baseline has 12,105 `M` lines: Task 11's `--update-baseline` removed 3,065 lines and added none (no `--accept`); the file then had 19,172 lines. The final-review fix (§3.1) added 3,065 `A` lines: `src/Compiler/src/Compiler/XSharpSyntax.Diff/baseline.tsv` now has 22,237 lines (header, 2,358 `F`, 12,105 `M`, 3,065 `A`, 4,708 `U`).

Classification (spec §2.3): **new**, **changed** and **unsupported+** fail the run; **fixed**, **unsupported−** and **stale** do not. Stale (hash changed, file new, file removed) takes a file out of every other result, so a corpus change never shows as hundreds of new diffs. `--update-baseline` never takes over a new or changed entry of an unchanged file; `--accept <glob>` does that explicitly per file.

### 3.1 Frozen allowlisted diffs (A lines)

The final whole-branch review found that the `when` entries 33–68 check only the old element: most have no `new` or `delta`, so after Task 11 a change of the new parser's value on one of the 3,065 diffs they allowlist (the end of a last, Q4 or Q14(a) member, for example) would have passed with exit 0, although the baseline watched these diffs before Task 11. Ruling (deviates from spec §2.2 "allowlisted diffs are not in the baseline"): a diff allowlisted by an entry **with** `when` is frozen in the baseline as an `A` line (`A`, path, area, rule, key, field, old, new; same escaping and sorting as `M`) and classified with the same multiset algorithm as the `M` lines, as a separate key set: an identity without an `A` line is new, a different old/new value is changed (both fail the run), an `A` line the run no longer produces is fixed; stale, `--update-baseline`, `--accept` and the crash exclusion are the same as for `M`. Entries without `when` (0–32) constrain old and new themselves (`old`/`new`/`delta`) and stay unfrozen. `report.md` lists new and changed frozen diffs in their own rows and sections ("allowlisted, frozen"); `report.json` carries `baseline` on each frozen diff and `fixedAllowlisted` in the `baseline` object. Test: `DiffRunTests.Run_WhenAllowlistedValueChange_ExitsOne`.

One-time migration, from the runner with this fix: a plain run (`final-fix-pre`) gave `M` new 0, changed 0, fixed 0, unsupported ±0, stale 0, and 3,065 frozen diffs new (exit 1, as expected); `--update-baseline --accept "**"` (`final-fix-migrate`) then added exactly 3,065 `A` lines and changed no other line (`git diff --numstat`: 3,065 added, 0 removed; no added `F`/`M`/`U` line). 3,065 equals the number of diffs with `allowlistIndex` ≥ 33 in that run's `report.json`. A plain run against the new file (`final-fix-plain`) exits 0 with all results 0 (`M` and `A`), 12,105 Mismatch and 3,065 Allowlisted diffs `known`.

## 4. Totals per field

Only the fields the triage touched changed (indexes folded); all others are identical to R1's final run:

| Area, field | R1 final | Run 2 | Δ | Removed by entries |
|---|---:|---:|---:|---|
| Entities span.stop | 1,179 | 209 | −970 | Q4 58, Q3/Q12 43–47, Q14(a) 33–35, 41, Q13 61 |
| Entities span.endLine | 1,171 | 202 | −969 | Q4 59, Q3/Q12 48–52, Q14(a) 36, Q13 62 |
| Entities span.endColumn | 1,165 | 220 | −945 | Q4 60, Q3/Q12 53–57, Q14(a) 37–39, 42, Q13 63 |
| Locals MissingInNew | 2,187 | 2,120 | −67 | unnamed local 64, `Set(` Value 66 |
| Locals ExtraInNew | 2,700 | 2,661 | −39 | Q14(a) locals 40 |
| Blocks MissingInNew | 64 | 31 | −33 | `Set(` block 65 |
| Locals span.startLine / endLine | 23 / 23 | 2 / 2 | −21 / −21 | Q17 ≥ 3: 67, 68 |
| **Total** | **15,170** | **12,105** | **−3,065** | |

Unsupported: 317 constructs, 79,276 diffs, identical to R1 §4 construct by construct.

## 5. Causes

`CauseAttributor.cs` gives every Mismatch one cause, first rule wins (spec §4, with the rulings of §9): `cascade`, `if-region`, `enum`, `attributes`, `xsparser:<quirk>`, `if-contains`, `member-kind`, `unattributed`. The cause is in `report.json` (`cause`) and in `report.md` ("Mismatches by cause"); it never affects the exit code (an attribution exception gives the cause `attribution-error`, none occurred).

### 5.1 Against R1 at the same state

`task10b` is the run after the attributor's fix round (commit `19d71ba836`, 15,170 mismatches, before the triage); it is the state R1 described. The final run is the evidence. The task10b column comes from that scratch run (not committed), like the confirmation counts Y of §6.2; the evidence of this report holds only the final run.

| Cause | R1 (§6, §5.4) | task10b | Δ vs R1 | Final (evidence) |
|---|---:|---:|---:|---:|
| cascade | 9,207 | 9,450 | +243 | 9,446 |
| attributes | 1,167 | 1,206 | +39 | 1,096 |
| `#if` (if-region + if-contains) | 1,003 (756 + 247) | 837 (785 + 52) | −166 | 837 (785 + 52) |
| enum | 111 | 111 | 0 | 111 |
| member-kind | 104 | 54 | −50 | 54 |
| xsparser:* (b-nx) | 3,170 | 3,041 | −129 | 90 |
| unattributed | 408 | 471 | +63 | 471 |
| **Total** | **15,170** | **15,170** | 0 | **12,105** |

R1's scratch scripts were not committed, so exact equality was the target, not a condition (spec §4). No group is off by more than a few hundred, and every difference has a mechanism:

- **cascade +243.** The locals part (Locals Missing/Extra of a Missing/Extra entity) reproduces R1 exactly: 4,658. The partner part (Entities Missing with a new entity at the same start, plus its Extra partner) is 4,536 vs R1's 4,549 (−13; partners matched by start offset only). New: `parentKeyDiffers` (spec §4) takes 40 non-enum diffs (VOSTRUCT/UNION members of a Missing VOStruct, 9 that R1 had as attributes, 7 member kinds), and the new-side cascade clause (ruling, §9) takes 216 anchorless ExtraInNew entities, 189 of which R1 counted as `#if`: members of a class that exists only inside an excluded `#if` branch, so their ParentPath names no old type.
- **attributes +39.** The attribute-twin rule (ruling, §9) attributes 273 anchorless Entities ExtraInNew whose same kind+name Missing twin starts with `[` (R1: 297, by R1's own pairing). Rule 4 precedes the xsparser rules, so 25 unnamed locals and 25 `Value` locals of attributed `[Fact]` methods are attributes here (R1: b-nx); 9 go to `parentKeyDiffers`.
- **`#if` −166.** The 189 diffs above. Without them the `#if` total would be 1,026 (+23). if-contains is much smaller (52 vs 247) because, with the spec's order, most diffs whose element contains an `#if` region already satisfy an earlier rule (84 lie inside a region by diff line, 27 are Q3/Q4 ends, 21 cascade); R1's scratch definition of "contains" was evidently wider.
- **member-kind −50.** R1 counted 38 VOSTRUCT-member Field MissingInNew as member kinds; with `parentKeyDiffers` first, those whose VOStruct is Missing are cascade, and 13 class fields without a VOStruct parent are unattributed. R1 §7 item 5 also named indexed PROPERTY, DEFINE, GLOBAL and _DLL; the attributor's rule covers multi-line PROPERTY, EVENT, OPERATOR, DESTRUCTOR and VOStruct/Union members only.
- **xsparser −129**, per quirk (task10b vs R1 §5.3): Q4 2,383 vs 2,441 (−58: R1's 58 memberless classes before END NAMESPACE; a Class has no parentPath, so `oldNextHasOtherParent` is false and they are unattributed). Q3/Q12 417 vs 406 (+11: entities followed only by pseudo-entities are "last non-pseudo", and Q3/Q12 precedes Q14(a) in rule order). Q14(a) 111 vs 117. `Set(` 37 vs 82 (−45: 20 SET blocks that are not `Set(` calls, mostly `SET DEFAULT TO (x)`, are unattributed, and 25 `Value` locals in `[Fact]` methods are attributes). Q17 ≥ 3 42 vs 46 (R1's 46 included 4 non-formula locals, R1 §8.1). Q13 42 vs 42. Unnamed local 9 vs 34 (25 → attributes). Q19 0 vs 2 (Q4 precedes Q19 in the spec's order).
- **unattributed +63.** In: the 58 memberless-class ends, 20 SET blocks, 2 non-formula Q17 locals. Out: the attribute and member-kind moves above.

### 5.2 Final run

| Cause | Mismatches | Share | Largest classes |
|---|---:|---:|---|
| cascade | 9,446 | 78.0 % | Locals ExtraInNew Method 2,437; Locals MissingInNew Method 2,036; Entities ExtraInNew Method 1,246 |
| attributes | 1,096 | 9.1 % | Entities ExtraInNew Method 169; customAttributes Method 113; sourceCode Method 113 |
| if-region | 785 | 6.5 % | Blocks ExtraInNew 384; Locals ExtraInNew Method 59; Entities ExtraInNew Function 48 |
| unattributed | 471 | 3.9 % | Blocks MissingInNew 31; blockTokens[*] Class 26; span.stop Class 24 |
| enum | 111 | 0.9 % | Entities MissingInNew EnumMember 111 |
| xsparser:Q3/Q12 | 90 | 0.7 % | span.endColumn / endLine / stop Method 23 / 22 / 22 |
| member-kind | 54 | 0.4 % | Entities MissingInNew Property 26; sourceCode Property 9; MissingInNew Event 7 |
| if-contains | 52 | 0.4 % | span.endColumn / endLine / stop Field 7 each |

Task 11 moved 3,065 diffs out of the mismatches; their causes in `task10b` were xsparser 2,951, attributes 110 (Q4/Q3 ends of attributed members, unnamed and `Value` locals of `[Fact]` methods) and cascade 4 (`Value` locals of a Missing owner). The 471 unattributed contain 91 b-nx diffs (§6.3: 69 memberless-class ends, 18 `SET DEFAULT TO` blocks, 2 Q17, 2 Q19); the other 380 are R1 §7 item 11 material for sub-project 2 (classes in appendix A).

## 6. Triage of the b-nx classes

### 6.1 Predicates

`OldFacts.cs` indexes the old dump once per file (entities with predecessor, successor and parent, pseudo-entities, `#if` regions, the Q17 prefix shift) and evaluates a closed list of 14 predicates on the diff's anchor (spec §3). The nine allowlistable ones may appear in an entry's `when` (AND); the five that describe new-parser issues (`parentKeyDiffers`, `oldStartsWithAttribute`, `insideIfRegion`, `containsIfRegion`, `enumMember`) are rejected by the loader (exit 2), so a new-parser gap cannot be allowlisted. An entry with `when` must also set `area` and `field` or a Missing/Extra `rule` (ruling, §9). No predicate was added or changed during the triage.

### 6.2 New entries: matches X, confirmed Y

Confirmation formulas (scratch harness over the run's old and new dumps, per matched diff):

- Q3/Q12: old span.stop ≥ the offset of the last non-blank character of the file.
- Q14(a) (33–39): the old element ends on its header line(s) (old endLine − startLine ≤ the line breaks in the old SourceCode) and the new element ends on a later line.
- Q14(a) locals (40): the owner has no old locals, or its old range is header-only.
- Q14(a) single-line (41, 42): old element on one line, the two characters after old span.stop are CRLF, new stop = old stop + 2 (the Q19 delta form; R1 appendix B lists Q14(a) as "allowlisted where the delta is −2").
- Q4: old span.stop ≥ the start of the parent type's last END block token, and old endLine ≥ its line.
- Q13 (1): old span.stop < span.start. Unnamed local: the old key's local name is empty.
- `Set(` block: the source at the block's token matches `set[ \t]*\(` (case-insensitive). `Set(` Value local: the local is `Value` and an old block starting with `Set(` lies in the owner's range.
- Q17 ≥ 3: the predicate is the formula (Old − New = newlines in the prefixes, R1 §5.6); checked Old − New ≥ 3.

| Entries | Quirk | Area, kind, field | `when` | X (final run) | Y |
|---|---|---|---|---:|---:|
| 33, 34, 35 | Q14(a) | Entities Function / Method / Constructor span.stop | `oldNextIsPseudo` | 14 / 4 / 2 | 14 / 3 / 2 |
| 36 | Q14(a) | Entities span.endLine (any kind) | `oldNextIsPseudo` | 21 | 20 |
| 37, 38, 39 | Q14(a) | Entities Function / Method / Constructor span.endColumn | `oldNextIsPseudo` | 14 / 4 / 2 | 14 / 3 / 2 |
| 40 | Q14(a) locals | Locals ExtraInNew | `oldNextIsPseudo` | 39 | 39 |
| 41, 42 | Q14(a) single-line | Entities span.stop delta −2, span.endColumn delta −3 | `oldNextIsPseudo` | 2, 19 | 2, 19 |
| 43–47 | Q3/Q12 | Entities Access / Constructor / Field / Function / Property span.stop | `oldIsLastEntity` | 2 / 14 / 17 / 2 / 72 | all |
| 48–52 | Q3/Q12 | same kinds, span.endLine | `oldIsLastEntity` | 2 / 14 / 17 / 2 / 72 | all |
| 53–57 | Q3/Q12 | same kinds, span.endColumn | `oldIsLastEntity` | 2 / 14 / 17 / 2 / 72 | all |
| 58, 59, 60 | Q4 | Entities span.stop / endLine / endColumn (any kind) | `oldNextHasOtherParent` | 827 / 827 / 785 | all |
| 61, 62, 63 | Q13 (1) | Entities Field span.stop / endLine / endColumn | `oldStopBeforeStart` | 14 each | all |
| 64 | unnamed local (C837) | Locals MissingInNew | `oldLocalUnnamed` | 34 | 34 |
| 65 | `Set(` | Blocks MissingInNew | `oldSetCallBlock` | 33 | 33 |
| 66 | `Set(` | Locals MissingInNew | `oldSetCallValueLocal` | 33 | 33 |
| 67, 68 | Q17 ≥ 3 | Locals span.startLine / endLine | `lineShiftIsPrefixNewlines` | 21 / 21 | all |
| **33–68** | | | | **3,065** | **3,062** |

The match counts are those of the evidence (`allowlistIndex` in `report.json.gz`); entries 0–32 match 45,395 as in R1. Order matters (first match wins) and is stated in the entries' reasons: Q14(a) before Q3/Q12 (a last entity followed only by pseudo-entities has the Q14(a) header range), and 41/42 before Q3/Q12 and Q4 (`oldNextHasOtherParent` is also true when the next entity is a pseudo-entity).

How the entries were narrowed: a first set of 18 kind-less entries matched 3,461 diffs, 3,409 confirmed. `oldIsLastEntity` also took 12 last members whose old end is not at EOF (8 Method/Assign in Runtime files that end at a trailing `#endregion`/`#endif` before END CLASS, OptionGroup's `Button`, and 3 last entities followed only by pseudo-entities), so Q3/Q12 was narrowed to the kinds without such a case (Access, Constructor, Field, Function, Property) and placed after Q14(a). The Q14(a) span.stop/endColumn entries took 18 single-line Fields/Properties for which the header-range formula does not apply, so they were narrowed to Function, Method, Constructor and the single-line ends got their own delta entries 41/42.

**The 3 unconfirmed diffs (X ≠ Y)** are `src/Runtime/XSharp.VFP.UI/OptionGroup.prg`, `OptionGroup|Method|Button|0`, span.stop/endLine/endColumn (entries 34, 36, 38). The method is the last non-pseudo entity, followed by `#include "ControlSource.xh"` and END CLASS; XsParser ends it at the end of the `#include` line (cf. Q11: the token before the END line is the preprocessor line's). It is an XsParser end quirk, but none of the three formulas holds. It has all three predicates, so any Method end entry takes it; leaving it out needs a negation or a new predicate. Ruling (§9): kept, named in entry 34's reason; the alternative was to return about 1,600 confirmed Q4 diffs to the baseline.

### 6.3 b-nx left in the baseline

183 diffs, against R1's 3,170. They are XsParser bugs that the nine predicates cannot separate from other causes:

| Class | Diffs | Cause in the run | Reason |
|---|---:|---|---|
| Q3/Q12 ends of Method and Assign (30 elements: 23 Method, 7 Assign) | 88 | `xsparser:Q3/Q12` | `oldIsLastEntity` cannot separate them from the 8 non-EOF last members (DataWinForm, DialogForm, FileStream, VariablesWindow.Designer, AceUnpublished, CdxOrderBag, Page, AnimationControl: a trailing `#endregion`/`#endif` before END CLASS). 22 of the 31 Method/Assign/Procedure elements are formula-confirmed Q3/Q12, most with old endColumn 0 at EOF. A predicate "old stop at EOF" would allowlist exactly the confirmed ones (§11). |
| Q14(a) end of `C968.prg` `Procedure Main` (span.stop, span.endColumn) | 2 | `xsparser:Q3/Q12` | The procedure is followed only by an `#xcommand` line, so it keeps its header range: Q14(a), not Q3/Q12. The attributor labels it Q3/Q12 because both predicates hold and Q3/Q12 comes first in the spec's rule order; Q14(a)'s span.stop/endColumn entries are narrowed to Function, Method, Constructor and the Q3/Q12 entries leave out Procedure. Its span.endLine is allowlisted by the kind-less entry 36. |
| Q4 ends of memberless classes before END NAMESPACE and another entity | 69 (stop 24, endLine 23, endColumn 22) | `unattributed` | A Class has no parentPath, so `oldNextHasOtherParent` is false. R1 counted 58 (its §5.3 Q4 row). A predicate "old stop past the parent's END" would cover them (§11). |
| `SET DEFAULT TO (x)` blocks (VFP tests: CommandTests 11, MiscTests 3, ATagInfoTests 2, IndexOnTrimTests 2) | 18 | `unattributed` | ParseBlock starts a SET accessor block for any line whose first keyword is SET (the `Set(` mechanism, XsParser.prg:1144-1158), but `oldSetCallBlock` requires `SET` directly followed by `(`. The attribution check counted 20 SET blocks that are not `Set(` calls; the triage's source check names these 18. |
| Q17 non-formula local line shifts | 4 (NtxOrderNavigate `nRes`, Old − New −14: 2 unattributed; FormattedString `lIsNumeric`, 59: 2 if-region) | `unattributed`, `if-region` | Old − New is not the prefix shift: the local is matched to another occurrence (R1 §8.1). |
| Q19 outside `src/Runtime` | 2 (`R922.prg` `frmGotoPage|Field|PageNo|0` span.stop 544 → 546 and span.endColumn 33 → 35, delta −2) | `unattributed` | No entry: `oldHasXmlDoc` tests the anchor's own XML doc, while Q19 is about the next entity's doc comment, so the predicate does not describe Q19. R1's other Q19-type ends are now taken by the Q4, Q3/Q12 and Q14(a) entries. |
| **Total** | **183** | | |

The remaining 380 unattributed diffs are not known XsParser bugs; they stay sub-project 2's "investigate" item (R1 §7 item 11).

## 7. Green-node cache and parallel runner

### 7.1 The cache bug (R1 §7 item 10)

`XsSyntaxFactory.SkippedEntity(...)` put a node of up to three tokens into the shared, static `SyntaxNodeCache`; `XsLanguageParser.Recovery.cs` then set `ErrorMark` (`ContainsSkippedText`, part of `NodeFlags.InheritMask`) on the cached object, so the cache held a node that was no longer `IsCacheable`, and the next lookup that hit it asserted in `GreenNode.IsCacheEquivalent`.

- **RED**: the parallel stress test (`ConcurrencyTests.Parse_ParallelCorpusAndCuts_NoAssertAndSameTrees`: 2,358 files plus 3,197 truncated corpus samples, the cuts of the recovery test, 5 rounds at 2 × ProcessorCount, throwing `TraceListener`, round trip and tree-hash equality with a sequential parse) did not fail before the fix: 0 of 3 runs, nor at 20 rounds and 4 × ProcessorCount. A hit needs a 31-bit hash collision with one of the few flagged entries (X# tokens are never shared between parses). The deterministic test `SkippedEntity_FactoryLookupOfSameTokens_NoAssert` (parse `END CLASS` as a skipped entity, then call the factory again with the same token list) failed every time on the unfixed code with "this.IsCacheable" via `XsSyntaxFactory.SkippedEntity → SyntaxNodeCache.TryGetNode → IsCacheEquivalent`; it proves the exact mechanism, and was accepted as the RED (ruling, §9).
- **Fix** (`c590eef192`): `ParseSkippedEntity` creates the node with the constructor, outside the cache, and sets the flag before the node is shared. SetFlags audit: the only other calls in `XSharpCodeAnalysis/XSharpSyntax` are in the `XsGreenToken` and `XsGreenTrivia` constructors. No file under `src/Roslyn` changed.
- **GREEN**: both tests pass; the stress test stays as the concurrency and determinism guard (about 2 m 20 s of the 3 m 31 s suite).

### 7.2 Parallel runner

`--threads n` (default: processor count, 20 here) runs the per-file new-side parse, adapter, comparison and attribution in `Parallel.For`; results are merged in corpus order, so the output does not depend on the thread count. The old side stays one `XsParserBaseline dump` process.

| Final run | Wall | Old side | New side | Diffs |
|---|---:|---:|---:|---|
| `--threads 1` | 466.0 s | 151.8 s | 313.7 s | `jq -c .diffs` MD5 `502a54c9bda8770053c94a557d509bef` |
| default (20) | 388.4 s | 151.7 s | 236.3 s | same MD5; `new\*.json` byte-identical (`diff -rq` empty) |

The new side gains only 1.33× on 20 threads (Task 7: 1.39×), the whole run 1.20×; the sequential old side (150 s) bounds it further. Workstation GC is the main suspect (§11).

## 8. Quirk catalogue changes (R1 appendix B)

Only the decision column changes; the mechanisms are as in R1.

| Id | R1 decision | Decision now |
|---|---|---|
| Q3, Q12 | b-nx | allowlisted 43–57 (`oldIsLastEntity`; Access, Constructor, Field, Function, Property); Method and Assign b-nx (88 diffs, §6.3). New observation: a last member followed by `#endregion`/`#endif` before END CLASS is not extended to EOF |
| Q4 | b-nx | allowlisted 58–60 (`oldNextHasOtherParent`, any member kind); memberless classes b-nx (69 diffs) |
| Q13 (1) | b-nx | allowlisted 61–63 (`oldStopBeforeStart`, Field) |
| Q14 (a) | allowlisted where the delta is −2 (30, 31), else b-nx | allowlisted 33–42 (`oldNextIsPseudo`: Function/Method/Constructor stop and endColumn, any kind endLine, locals ExtraInNew, single-line delta −2/−3), plus 30/31 in `src/Runtime`; `C968` Procedure Main b-nx (2 diffs) |
| Q17 | allowlisted 2–5 (delta 1, 2); delta ≥ 3 b-nx | delta ≥ 3 allowlisted 67/68 (`lineShiftIsPrefixNewlines`); non-formula shifts b-nx (4 diffs) |
| Q19 | allowlisted 30/31 in `src/Runtime`; elsewhere b-nx | unchanged; 2 diffs (one element) b-nx outside `src/Runtime` (no predicate describes the next entity's doc comment) |
| `Set(` | b-nx | allowlisted 65 (block) and 66 (`Value` local); `SET DEFAULT TO (x)` blocks b-nx (18 diffs) |
| unnamed local | b-nx | allowlisted 64 (`oldLocalUnnamed`) |
| — (new) | | A member that ends before a trailing `#include` and END CLASS ends at the end of the `#include` line (cf. Q11; OptionGroup.prg, 3 diffs, allowlisted by 34/36/38 as a documented exception, §6.2) |

## 9. Rulings that changed spec behaviour

The rulings are numbered here by theme; the full list, in the order they were made and with their costs, is in this step's SDD ledger (`.superpowers/sdd/2026-10-13-parser-phase1-regression-guard/progress.md`).

1. **A missing baseline file is a setup error** (exit 2) unless `--update-baseline` or `--self-check`; spec §2.1 said "a missing file is an empty baseline", which with "file not in baseline → stale" let a mistyped or absent baseline pass every run with exit 0.
2. **A crashed file is excluded from the baseline**: its `F`/`M`/`U` entries are kept unchanged, none counts as fixed, stale or new, the report lists it as "Not compared (crash)", and the crash still fails the run. Otherwise an update could let a crash erase known diffs.
3. **A `when` entry must also set `area` and `field` or a `MissingInNew`/`ExtraInNew` rule**: facts on a Locals diff are evaluated on the owner entity, so an entry without them would allowlist thousands of unrelated diffs.
4. **RED for the cache fix was the deterministic test**, not the stress test (§7.1); spec §5.1 asked the stress test to fail reliably first.
5. **Enum before the `parentKeyDiffers` cascade**: rule 1 uses `parentKeyDiffers && !enumMember`, so the 111 EnumMember diffs reach `enum` (strict rule order made it unreachable).
6. **Attribute twin**: rule 4 also attributes an anchorless Entities ExtraInNew whose same kind+name Missing twin (paired by occurrence order) starts with `[` (273 diffs).
7. **New-side cascade clause**: an anchorless ExtraInNew entity or local is cascade when its parent (or owner) key is itself Missing/Extra in the file, or its ParentPath names no old type entity; the 189 such diffs inside excluded `#if` branches stay cascade (the `#if` count is 189 lower than with R1's grouping).
8. **The 3 OptionGroup diffs** stay allowlisted by entries 34/36/38 as a documented exception (§6.2).
9. **Residue left in the baseline**: Q3/Q12 Method/Assign/Procedure ends (90), memberless-class Class ends (69), `SET DEFAULT TO` blocks (18), non-formula Q17 (4); with the 2 Q19 diffs 183 in total (§6.3).
10. **Diffs allowlisted by a `when` entry are frozen as `A` lines** (final review, §3.1): spec §2.2 kept every allowlisted diff out of the baseline, which left the new side of the 3,065 `when`-allowlisted diffs unguarded.
11. Smaller: YCommand/YTranslate count as pseudo kinds (same `ParsePPLine` path); `insideIfRegion` uses the diff's line (the new element's when there is no old one); `parentKeyDiffers` stays anchor-based (the new-side clause covers the anchorless case); `Program.Run` is public (InternalsVisibleTo caused CS0436 with the tests' corpus helper).

## 10. README

`src/Compiler/src/Compiler/XSharpSyntax.Diff/README.md` documents the options (`--files`, `--allowlist`, `--baseline`, `--update-baseline`, `--accept`, `--self-check`, `--threads`, `--corpus`), the baseline file and its line types, the six results and the exit code, `--accept`, `when` with the nine allowlistable predicates and the five that are rejected, the `when` area/field rule, and the causes. It now also points to this report for entries 33–68 and the updated catalogue, and states that entry order matters. `rg -i ratchet src/Compiler/src/Compiler/XSharpSyntax.Diff` finds nothing.

## 11. Follow-ups

1. **Predicate "old stop past the parent's END"**: would make the Q4 entries 58–60 independent of entry order (today they have no kind filter and rely on 41/42 coming first) and cover the 69 memberless-class ends.
2. **Predicate "old stop at EOF"**: would allowlist the confirmed Q3/Q12 Method/Assign ends (88 diffs, 22 of 31 elements confirmed) without taking the 8 last members that end at `#endregion`/`#endif`.
3. **Red `SyntaxNode.Span` throws** (found in Task 6): `TreeDump.Dump`, and so `SyntaxNode.Span`, throws a `NullReferenceException` in `GreenNode.GetTrailingTriviaWidth` on at least one corpus tree, because `GetLastTerminal()` returns null when the last child is a node whose slots are all null. Any IDE code reading `.Span` or `.Width` on such a node would throw. The stress test compares `TreeDump.Full` (green structure with trivia) to avoid it. **Fixed in b5ee8ca57f:** the token-less nodes are an empty `StatementBlock` (a body without statements; ~30 corpus files, every method/constructor whose body is its last child) and an omitted `ArgumentSyntax` (also at either end of an argument list, `F( ,1)` / `F(1, )`, where the list's `Span` threw). Under `#if XSHARP`, `GetFirstTerminal`/`GetLastTerminal` fall back to a search that skips token-less nodes when the fast path ends in null; the result is unchanged whenever the fast path finds a terminal. `SpanTests` reads `Span` of every node of the corpus files and of the truncated samples. The stress test keeps comparing `TreeDump.Full` only: red spans are derived from the green widths, so equal `Full` dumps imply equal `Dump`s and hashing `Dump` as well would add nothing.
4. **Parallel speed-up only 1.3–1.4× on 20 threads** (Task 7, §7.2): workstation GC suspected; try `DOTNET_gcServer=1` or `<ServerGarbageCollector>`.
   **Measured on the stress test (2026-10-14, i7-12700, 20 logical processors, stress test alone, temporary instrumentation).** Caveat: these runs were disturbed, at first attributed to external load, most likely mainly by Windows running the test host on the efficiency cores (see the E-core entry further down). Input sizes and allocation volumes do not depend on that; all times, core counts and lock waits below do and are indicative only.
   - Input per round: 5,555 inputs, 143 MB of text (mostly the truncated cuts, prefixes of the same 200 files), 855 inputs above 42,500 characters; `TreeDump.Full` produces 1.65 GB per round (11.5× the text). The test does this 6× (one sequential reference pass and 5 parallel rounds).
   - Sequential pass, 66 s: lexing (`XsTokenAdapter.Lex`) ~33 s, the parser on top ~10 s, round trip (`ToFullString`) ~8 s, `TreeDump.Full` ~9 s, SHA-256 ~1.5 s; 18.6 GB allocated (~130 bytes per input character).
   - Workstation GC, 2 × ProcessorCount threads: 47 s per round, 26 s of it GC pause, 2.0 cores used; stress test 6 m 21 s. Server GC (`DOTNET_gcServer=1`): 24.5 s per round, ~5 s GC pause, ~4.3 cores; stress test 3 m 46 s.
   - Thread count, server GC: 4 threads 29.7 s, 8 threads 30.5 s, 12 threads 30.9 s, 40 threads ~24.5 s per round; CPU stays at ~3.5–4.5 cores and ~100 s per round regardless. `Monitor` lock waits (ContentionStop): 0.1 s at 4 threads, 2.7 s at 8, 12 s at 12, 40–210 s at 40 (about half of them already in a lex-only pass). GC suspension stays below 1 s.
   - Ruled out: large-object-heap allocations (the same allocations without the parser take 1.4–2.1 s per round).
   - Not found: lexing alone at 8 threads uses only 5 cores (31 s → 11 s) without enough lock or GC wait to explain the rest; needs a profiler with thread-wait stacks (`dotnet-trace`). Most likely the E-core placement described further down.
   - The 5–9 min stress test times of these runs (against ~2 m 20 s in §7) were not the code: none of the changes since touch the lexing or parsing path.
   - Applied: `<ServerGarbageCollection>true</ServerGarbageCollection>` in XSharpSyntax.Tests.csproj and `MaxDegreeOfParallelism = ProcessorCount` (was 2 × ProcessorCount) in the stress test. The next run: stress test 1 m 2 s, whole suite (8,831 tests) 1.8 min.
   - **A/B (2026-10-14, stress test alone, 3 repetitions per configuration, order rotated per repetition, GC switched with `DOTNET_gcServer`, foreign load = total CPU minus the test processes, sampled every 5 s):**

     | Configuration | Runs (s) | Mean (s) | Test process cores (avg) | Foreign cores (avg) |
     |---|---|---|---|---|
     | Workstation GC, 2 × ProcessorCount | 333, 381, 334 | 349 | 1.6–1.8 | 2.1–3.1 |
     | Workstation GC, ProcessorCount | 333, 344, 339 | 339 | 1.7–1.8 | 2.5–2.6 |
     | Server GC, 2 × ProcessorCount | 190, 192, 201 | 194 | 3.3–3.5 | 1.1–1.9 |
     | Server GC, ProcessorCount (committed) | 178, 205, 197 | 193 | 3.2–4.4 | 1.0–1.4 |

     Server GC makes the stress test about 1.8× faster, consistently in every repetition. The thread count makes no measurable difference (within the spread of the repetitions); it stays at ProcessorCount because the extra threads only add lock waiting.
   - The absolute times varied between sessions far more than within one: 1 m 2 s in the commit run above, ~3 min for the same configuration in the A/B an hour later, with only 1–3 foreign cores busy on average. **Cause: Windows ran the test host on the efficiency cores.** The i7-12700 has 8 P-cores (logical processors 0–15, mask `0xFFFF`) and 4 E-cores (16–19, mask `0xF0000`). Stress test, server GC, interleaved, 3 runs each, affinity set with `start /affinity`:

     | Affinity | Runs (s) | Test process cores (avg) |
     |---|---|---|
     | P-cores only | 69, 68, 69 | 6.9–7.3 |
     | E-cores only | 213, 217, 210 | 2.4–2.5 |
     | All (default) | 69, **198**, 72 | 8.1 / **3.4** / 8.0 |

     Without an affinity the time is bimodal, and the slow run matches E-cores-only in time and cores. Before the fix 13 of 16 unpinned runs this day were slow (all 12 A/B runs above, 1 of 3 here), so the A/B compared equal conditions and its 1.8× holds; the absolute times of §7 and of the earlier runs in this item only show where the test landed.
   - **Fix:** the test assembly opts out of Windows power throttling (EcoQoS) in a module initializer (`PowerThrottling.cs`: `SetProcessInformation(ProcessPowerThrottling)`, ControlMask = ExecutionSpeed, StateMask = 0); `PowerThrottlingTests` checks that the opt-out is in effect. Afterwards 6 of 6 unpinned runs took the fast path: 94, 73, 69, 73, 78, 80 s (6.4–8.4 cores; the 94 s run had the most foreign load, 3.8 cores). That points to EcoQoS rather than Thread Director alone as the mechanism; 6 runs are a small sample.
   - **`dotnet-trace` on a P-core-pinned run** (profiles `dotnet-common` + `dotnet-sampled-thread-time`, contention events; stress test 1 m 9 s, passed): no scaling problem. The "~7 cores" was the average over the whole test, including the single-threaded sequential pass (~33 s). The 5 parallel rounds take ~36 s together (~7.2 s per round), about 4.6× the sequential pass on 16 threads; the workers are busy ~80% of that time, the rest is mostly idle thread-pool threads at the end of each round (`LowLevelLifoSemaphore.WaitForSignal`) and the I/O poller. Inclusive shares of the parse: lexing about half (`XsTokenAdapter.Lex`, mostly `XSharpLexer.NextToken`), the parser itself ~15%, the test's own work (round trip, `TreeDump.Full`, SHA-256) ~30%, consistent with the Stopwatch split above.
   - **False lead, checked:** the trace put 21–26% self time on `XSharpLexer.get_KwIds` (a global `lock (kwlock)` taken for every identifier in `findKeyWord`). Caching `KwIds` per lexer instance in a temporary build changed nothing: stress test 69/68/68 s against 68/70/69 s (pinned, the changed DLL verified loaded). EventPipe samples only at safe points, so the self time was misattributed; the 12% on `handleTrivia → ToImmutableArray` is suspect for the same reason. Self times from this profiler need an A/B before anyone acts on them; the coarse inclusive shares agree with the Stopwatch measurements.
   - Open: the lexer (half of the parse time, follow-up 5) is the only remaining lever. The thread-count and core figures at the top of this item were most likely taken on the E-cores; the trace above supersedes them.
5. **Adapter performance** (spec §1, out of scope): a fresh lexer per trivia, O(n·m) `ApplyFollowingEntityRule`, O(n²) `InsideOtherEntity`.
6. `oldSetCallBlock` could accept `SET <word> TO (` only if XsParser's block rule is mirrored more closely; until then the 18 `SET DEFAULT TO` blocks stay in the baseline.

## 12. Reproduce and trace

From the repository root:

```
msbuild src\Compiler\src\Compiler\XSharpSyntax.Diff\XSharpSyntax.Diff.csproj -restore "-t:BuildOldSide;Build" -p:Configuration=Debug -p:Platform=AnyCPU "-p:SolutionDir=<repo>\src\\"
Artifacts\bin\XSharpSyntax.Diff\Debug\net9.0\XSharp.Syntax.Diff.exe --out <dir>
```

Exit code 0 with the committed allowlist and baseline. `report.json.gz` holds every diff with file, area, category, rule, key, field, old, new, line, `allowlistIndex` for allowlisted diffs, `cause` for mismatches, and `baseline` for mismatches (and, since §3.1, for frozen allowlisted diffs), so the tables of this report reproduce with jq:

```
jq -r '.diffs[]|select(.category=="Mismatch")|.cause' report.json | sort | uniq -c | sort -rn
jq -r '.diffs[]|select(.category=="Allowlisted")|.allowlistIndex' report.json | sort -n | uniq -c
jq -r '.diffs[]|select(.category=="Mismatch")|[.area,.rule,((.field//"-")|gsub("[[][0-9]+[]]";"[*]")),(if .area=="Blocks" then "-" else (.key|split("|"))[1] end),.cause]|join(" ")' report.json | sort | uniq -c | sort -rn
```

The confirmation counts Y of §6.2 come from a scratch harness over the run's `old\` and `new\` dumps with the formulas listed there (not committed).

## Appendix A. Mismatch classes with 10 or more occurrences (final run)

46 classes, 11,627 diffs; 113 smaller classes, 478 diffs. Parts by cause, from `report.json.gz`.

| # | Area | Rule | Field | Kind | Count | Causes |
|---|---|---|---|---|---:|---|
| 1 | Locals | ExtraInNew | - | Method | 2510 | cascade 2437; if-region 59; unattributed 10; attributes 4 |
| 2 | Locals | MissingInNew | - | Method | 2046 | cascade 2036; if-region 7; unattributed 3 |
| 3 | Entities | ExtraInNew | - | Method | 1444 | cascade 1246; attributes 169; if-region 29 |
| 4 | Entities | MissingInNew | - | Method | 1143 | cascade 1141; attributes 2 |
| 5 | Entities | ExtraInNew | - | Property | 651 | cascade 599; attributes 49; if-region 2; unattributed 1 |
| 6 | Entities | MissingInNew | - | Property | 616 | cascade 589; member-kind 26; attributes 1 |
| 7 | Blocks | ExtraInNew | - | - | 386 | if-region 384; unattributed 2 |
| 8 | Entities | ExtraInNew | - | Field | 371 | cascade 355; if-region 14; unattributed 2 |
| 9 | Entities | MissingInNew | - | Field | 356 | cascade 342; unattributed 13; if-region 1 |
| 10 | Entities | ExtraInNew | - | Constructor | 224 | cascade 175; attributes 49 |
| 11 | Entities | MissingInNew | - | Constructor | 168 | cascade 168 |
| 12 | Entities | Value | span.endColumn | Method | 150 | attributes 101; xsparser:Q3/Q12 23; unattributed 20; if-region 4; if-contains 2 |
| 13 | Entities | Value | span.endLine | Method | 144 | attributes 101; xsparser:Q3/Q12 22; unattributed 14; if-region 5; if-contains 2 |
| 14 | Entities | Value | span.stop | Method | 144 | attributes 101; xsparser:Q3/Q12 22; unattributed 14; if-region 5; if-contains 2 |
| 15 | Entities | Value | sourceCode | Method | 132 | attributes 113; unattributed 14; if-region 5 |
| 16 | Entities | Value | span.start | Method | 118 | attributes 113; if-region 5 |
| 17 | Entities | Value | span.startLine | Method | 118 | attributes 113; if-region 5 |
| 18 | Entities | Value | customAttributes | Method | 114 | attributes 113; if-region 1 |
| 19 | Entities | MissingInNew | - | EnumMember | 111 | enum 111 |
| 20 | Locals | ExtraInNew | - | Function | 56 | if-region 25; cascade 19; unattributed 12 |
| 21 | Locals | ExtraInNew | - | Constructor | 49 | cascade 49 |
| 22 | Entities | ExtraInNew | - | Function | 48 | if-region 48 |
| 23 | Entities | ExtraInNew | - | Class | 45 | cascade 27; if-region 12; attributes 6 |
| 24 | Entities | ExtraInNew | - | Access | 43 | cascade 43 |
| 25 | Locals | MissingInNew | - | Constructor | 39 | cascade 38; unattributed 1 |
| 26 | Entities | MissingInNew | - | Class | 35 | cascade 35 |
| 27 | Entities | ExtraInNew | - | Assign | 32 | cascade 32 |
| 28 | Blocks | MissingInNew | - | - | 31 | unattributed 31 (18 `SET DEFAULT TO`, §6.3) |
| 29 | Entities | Value | blockTokens[*] | Class | 26 | unattributed 26 |
| 30 | Entities | Value | span.stop | Class | 25 | unattributed 24 (memberless-class Q4, §6.3); if-region 1 |
| 31 | Entities | Value | span.endLine | Class | 24 | unattributed 23 (memberless-class Q4); if-region 1 |
| 32 | Locals | ExtraInNew | - | Assign | 23 | cascade 21; if-region 2 |
| 33 | Entities | Value | span.endColumn | Class | 22 | unattributed 22 (memberless-class Q4) |
| 34 | Entities | MissingInNew | - | Access | 19 | cascade 19 |
| 35 | Entities | Value | sourceCode | Constructor | 18 | unattributed 10; attributes 8 |
| 36 | Locals | ExtraInNew | - | Access | 17 | cascade 17 |
| 37 | Locals | MissingInNew | - | LocalFunc | 17 | cascade 17 |
| 38 | Entities | Value | span.startColumn | Method | 16 | attributes 16 |
| 39 | Entities | MissingInNew | - | Assign | 15 | cascade 15 |
| 40 | Entities | Value | span.endColumn | Field | 14 | if-contains 7; unattributed 7 |
| 41 | Entities | Value | typeName | Method | 13 | unattributed 11; attributes 1; if-region 1 |
| 42 | Entities | Value | namespace | Class | 11 | unattributed 11 |
| 43 | Entities | Value | parameters[*] | Method | 11 | unattributed 7; attributes 2; if-region 2 |
| 44 | Entities | Value | parameters[*].span.endColumn | Method | 11 | unattributed 8; if-region 3 |
| 45 | Entities | Value | parameters[*].span.stop | Method | 11 | unattributed 8; if-region 3 |
| 46 | Blocks | Value | children[*] | - | 10 | unattributed 10 |

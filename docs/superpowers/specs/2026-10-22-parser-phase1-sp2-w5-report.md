# Phase 1 SP2 W5 Report: Long Tail, Push Gate and SP2 Close

| | |
|---|---|
| **Status** | Wave report of W5 (spec §5 row W5, §4.4) and closing report of sub-project 2; plan Task 11 (part 11b, Ruling P4) |
| **Date** | 2026-10-22 |
| **Spec** | `2026-10-14-parser-phase1-sp2-grammar-gaps-design.md` (§2.1 gates as amended by D3, §2.2 oracle, §4.4 wave procedure, §5 row W5) |
| **Plan** | `docs/superpowers/plans/2026-10-19-parser-phase1-sp2-w5.md` (plan commit `b9dd04e070`, decisions in `c47eeb95bc` (D2) and `618daff2bb` (D3, D4); code base `f19cfb7807`) |
| **Basis** | W4 report `2026-10-19-parser-phase1-sp2-w4-report.md` (cited as W4); W0–W3 reports (W0 … W3); report 1 / report 2 (R1, R2) for the quirk catalogue |
| **Branch** | `feature/parser-phase1-diff`. Measured state: HEAD `146856c230` (the final fix wave), clean tree; gate run, performance and pinned suite all on it (Task 11a re-run, Ruling F-2) |
| **Corpus** | Core/VO, 2,358 files (unchanged since R1; `git diff f19cfb7807 HEAD -- src/Runtime src/CompilerTests` is empty). D3 classes: in-scope 2,187, foreign-dialect 167, invalid-code 4 |
| **Old side** | `Artifacts\Shared\Debug\XSharp.VSParser.dll` (2026-10-14 19:00:47) and `XSharp.CodeModel.dll` (19:00:50), as in W0–W4; not rebuilt |
| **Evidence** | `phase1-evidence/sp2-w5/`: `report.json.gz` and `report.md` of the gate run, `gate-run.md` (gate object, conditions, harness, thread check), `self-check.md`, `oracle-first-diagnostic.txt`, `when-entries-confirmed.txt` (harness output, §5.3), `accepted-files.tsv` (every accepted file with its entries and reasons, §6), `residue.tsv` (every in-scope residue line with its outcome, §6.3), `bench-before.json` / `bench-after.json` (§10; user-name paths replaced by `<user>`) |

Sources of the numbers: the gate run, the measurements and the suite are the Task 11a re-run
(`.superpowers/sdd/2026-10-19-parser-phase1-sp2-w5/task-11a-rerun-report.md`, cited as T11a; the first Task 11a run on
`79b260a2dc` was superseded by Rulings F-2 and F-6); the per-task numbers come from the task reports in the same folder (cited as
T1 … T10, and FF for `final-fix-report.md`); the before/after tables of §4.1 were joined from the W4 and W5 `report.json.gz` for
this report.

## 1. Result

**Every in-scope Core/VO construct of the W5 list is a real node now — typed literal arrays, STACKALLOC and array creation,
conditional access, `GLOBAL::`, `::Name`, late and generic members, casts with keyword-like operands, tuples and designations,
LINQ, AWAIT, the lambda forms, VO `[ParamArray]`, `EXPORT LOCAL`/`DLLEXPORT` and comma-separated expression statements —, UDC
lines are opaque nodes checked against the rule words (D2 a+), and every remaining in-scope mismatch is a named XsParser quirk.
The push gate passes: the gate run (`--gate`, oracle on, `146856c230`) exits 0 with in-scope U 0, in-scope M 1,206 all
`xsparser:*` (49 causes), in-scope V 0, zero crashes.**

| Run | Unsupported | Allowlisted | Mismatch | A lines | V lines | Crash | Exit |
|---|---:|---:|---:|---:|---:|---:|---:|
| Before W5 (`w5start` on `f19cfb7807`, identical to the W4 final run) | 648 | 72,838 | 2,000 | 10,726 | 193 | 0 | 0 |
| **After W5** (gate run on `146856c230`, new baseline) | **169** | **73,614** | **1,620** | **11,455** | **1** | **0** | **0** |
| Change | −479 | +776 | −380 | +729 | −192 | 0 | |

By scope class (D3; `report.md` "Gate view"; the start split is the Task 1 run on the unchanged W4 baseline, its in-scope M
derived as 2,000 − 373 − 20):

| Scope class | Files | U before → after | M before → after | V before → after |
|---|---:|---:|---:|---:|
| in-scope | 2,187 | 339 → **0** | 1,607 → **1,206** (non-`xsparser:*` 290 → **0**) | 189 → **0** |
| foreign-dialect | 167 | 286 → 149 | 373 → 394 | 4 → 1 (C970) |
| invalid-code | 4 | 23 → 20 | 20 → 20 (C461 `cascade`) | 0 → 0 |

**Push-gate verdict per condition** (spec §2.1 as amended by D3; `gate-run.md`, T11a §1–§3):

| Condition | Value | Verdict |
|---|---|---|
| Gate A: runner exit 0 against the committed baseline, no crash | exit 0; crashes old 0, new 0, comparer 0, oracle 0 | **PASS** |
| Gate A: in-scope `U` 0 | `gate.inScopeUnsupported` 0 | **PASS** |
| Gate A: every in-scope `M` cause `xsparser:*` | 1,206 lines under 49 causes, 0 other | **PASS** |
| Gate C1: in-scope `V` 0 (or allowlisted) | `gate.inScopeV` 0; `oracle-allowlist.json` empty | **PASS** |
| Gate run judged (fix wave, Important 1) | `oracleRan` true, `partial` false, `verdict` "PASS" | **PASS** |
| Scope bookkeeping | `staleInvalidCode` [], `unusedScopeEntries` [] | **PASS** |
| Harness (`when` entries) | exit 0, X 11,455, Y 11,418, known exceptions 37, not confirmed 0 | **PASS** |
| Thread check | `--threads 1` gives the same `.diffs, .oracle` and `.gate` MD5 | **PASS** |
| Gate 0: net48 incremental p95 with diagnostics, aggregate < 10 ms | median of the two after runs **2.215 ms** (before 2.008) | **PASS** |
| Gate 0: full parse not slower than lex + XsParser (net48, same run) | **3,397 ms** vs **10,275 ms** (medians) | **PASS** |
| Tests green | **10,546** tests, 0 failed, 2 m 22 s pinned | **PASS** |
| Round trip, recovery, stress | round-trip and truncation tests in the suite; `--stress 100000 --seed 11` with the W5 specials: 0 mismatches (T10 §1, FF) | **PASS** |

- **D3** (§8): the in-scope class carries the gate; the 167 foreign-dialect and 4 invalid-code files keep their frozen lines
  (foreign U 149 / M 394 / V 1, invalid U 20 / M 20 / V 0) for the dialect sub-project.
- **D4** (§10): the stop rule is **not triggered** (net48 aggregate p95 at most 2.215 ms of 5 ms; the largest new-parser
  per-document p95 of all four runs 3.878 ms of 10 ms), so the perf step stays after W5.
- **Construct list** (§3): every in-scope row is at 0. Unsupported 648 → 169 (69 → 40 constructs), all foreign-dialect or invalid
  code.
- **Mismatch** (§4): 609 `M` lines became frozen `A` lines through the new facts and entries 97–105 (Task 8), 154 known lines got a
  quirk cause (`unattributed` 104, `cascade` 32, `if-contains` 12, `if-region` 6), 229 new lines (in-scope 112, all `xsparser:*`; foreign 117) were reviewed and accepted. `if-contains`, `if-region`
  and in-scope `cascade`/`unattributed` are 0.
- **Accepted** (§6): 240 files, one by one; residue 85 lines (`residue.tsv`). **No line was found where the new parser or the
  adapter is wrong.**
- **New quirks** (§9.1): Q68–Q82 (next free **Q83**).
- **Oracle** (§7): "ANTLR ok, new error" 193 → **1** (C970, foreign-dialect), "ANTLR error, new ok" 0 → 0; every W4
  first-diagnostic row is gone.
- **Node shapes** (§9.2): 24 new kinds; changed shapes by Rulings T2-1, T3-2, T5-3, T10-1, T10-2 and in Tasks 2, 4 and 6.
- **Cost** (§10): Gate 0 passes with the margin of W4. The net48 concat-vo per-document p95 without diagnostics is 3.22 ms
  (median; W4 2.82), noisy between runs and recorded for the D4 perf step.
- **Final review and fix wave** (range `f19cfb7807..79b260a2dc`, commit `146856c230`): verdict "with fixes", no Critical; two
  Important findings (`--gate` could pass without the oracle; Q80 checked the consequence only) and Minors 3–7 fixed in one wave
  (Ruling F-1), Minor 8 to the D4 perf step; one regression of that wave and two pre-existing C1 splits are parked (§11, §16).
- **Test suite** (§15): **10,546 tests green, 2 m 22 s pinned** (W4 10,193 after its fix wave; +353).

## 2. Runs

Commands from the repository root, output in the session scratchpad. The gate, self-check and benchmark runs of T11a were pinned
to the P-cores (`start "" /affinity FFFF /b /wait`); the task runs as their reports say. Build:
`msbuild src\XSharpSyntax.slnx -restore -p:Configuration=Debug -p:Platform=AnyCPU` (exit 0, no change under `Generated`;
DLLs 2026-10-22 02:04, after HEAD's commit time 01:53:22).

| Run | Command / state | Unsupported | Allowlisted | Mismatch | Baseline result | Exit | Wall |
|---|---|---:|---:|---:|---|---:|---:|
| w5start | default, oracle on, `f19cfb7807` (plan) | 648 | 72,838 | 2,000 | all 0 (= W4 final) | 0 | 288 s |
| t1 | Task 1, first gate view on the W4 baseline | 648 | | 2,000 | all 0; gate FAIL as expected (in-scope U 339, M non-`xsparser` 290, V 189) | 0 | |
| w5 / t10r-w5b | Task 10 review run, oracle on, `e072ff015d` | | | | M new 229, A new 731 / changed 4, U+ 1; fixed M 609, A 2, V 189 (t10r-w5b: 190) | 1 | |
| t10r-upd | `--update-baseline` | | | | fixed entries dropped (609 M, 2 A, 190 V), 95 files' U counts lowered | 1 | |
| acc-1…240 | `--files <f> --update-baseline --accept <f>`, one run per reviewed file | | | | each exit 0 | 0 (all 240) | |
| t10r-final | plain, after part 1 | 169 | | 1,620 | all 0; gate FAIL (in-scope V 2: C373, R902) | 0 | 269.8 s |
| t10s-final / t10s-t1 | plain after Rulings T10-1/T10-2; `--threads 1` | 169 | | 1,620 | all 0; V fixed 2 (dropped by `t10s-upd`); gate PASS | 0 | |
| t10f1-full | Task 10 fix round 1 | 169 | | 1,620 | gate object and every diff with its cause identical to t10s-final | 0 | |
| ffix corpus3 | final fix wave, `--gate` | 169 | | 1,620 | all 0; every diff, oracle row, command-lines table and gate number identical to the superseded 11a run | 0 | |
| **gate (evidence)** | `--gate`, oracle on, 16 threads, `146856c230` | **169** | **73,614** | **1,620** | all 0 (M, A, U, V new/changed/fixed 0; stale 0) | **0** | 272.1 s |
| gate-t1 | `--gate --threads 1` | 169 | 73,614 | 1,620 | all 0 | 0 | 332.1 s |
| self | `--self-check` | 0 | 0 | 0 | 0 differences | 0 | 155.1 s |
| stress | `XSharp.Syntax.Bench --stress 100000 --seed 11`, W5 specials (Task 10; again on the fix wave's tree) | | | | `mismatches 0` | 0 | |

**Thread check** (T11a): `jq -c '.diffs, .oracle' report.json` MD5 `6915b1bd5bc53cb7d7987b67036ed737` for gate and gate-t1 (also
the value of the superseded run and of Task 10's final runs), `jq -c '.gate'` MD5 `8b82e6124ad9bad6458c5f00f5074ed0` for both,
`diff -rq` of the two `new\` folders empty. The superseded first gate run on `79b260a2dc` (Ruling F-6) had the same totals; its
gate object lacked the fix wave's `oracleRan`, `partial` and `verdict` fields.

**Per-task gate view** (full runs with the oracle unless noted; each task's report; exit 1 of the task runs only from lines not
yet accepted, Ruling T3-1):

| After | In-scope U | In-scope M non-`xsparser` | In-scope V | Foreign U / M / V | Invalid U / M | Source |
|---|---:|---:|---:|---|---|---|
| start (t1) | 339 | 290 | 189 | 286 / 373 / 4 | 23 / 20 | T1 |
| Task 2 | – | – | smoke: 92 of the 116 `'identifier' expected` V files agree | | | T2 §5 |
| Task 3 (t3-full) | 133 | 290 | 43 | 283 / 376 / 3 | 23 / 20 | T3 §5 |
| Task 4 (t4-full) | 90 | 310 | 9 | 275 / 376 / 1 | 23 / 20 | T4 |
| Task 5 (t5-full) | 82 | 310 | 4 | 275 / 376 / 1 | 23 / 20 | T5 |
| Task 6 (t6-full, t6-r3-ctl) | 68 | 310 | 3 | 275 / 376 / 1 | 23 / 20 | T6, T7 control |
| Task 7 (t7-ctl, after Ruling T7-1) | **0** | 309 (if-contains 177, unattributed 120, if-region 12) | 3 | 149 / 490 / 1 | 20 / 20 | ledger |
| Task 8 (t8-full2) | 0 | 82 (unattributed) | 3 | 149 / 394 / 1 | 20 / 20 | T8 |
| Task 9 (`--no-oracle`) | 0 | 82 | (no oracle) | 149 / 394 / – | 20 / 20 | T9 |
| Task 10 part 1 (t10r-final) | 0 | **0** | 2 (C373, R902) | 149 / 394 / 1 | 20 / 20 | T10 §4 |
| Task 10 part 2 (t10s-final) | 0 | 0 | **0** | 149 / 394 / 1 | 20 / 20 | T10 §11 |
| **gate** | **0** | **0** | **0** | 149 / 394 / 1 | 20 / 20 | `gate-run.md` |

`baseline.tsv` after W5: 15,502 lines (header, 2,358 `F`, 1,620 `M` (W4 2,000), 11,455 `A` (10,726), 67 `U` lines summing to
169 (W4 160 lines, 648), 1 `V` (193): C970), UTF-8 without BOM, LF. `git diff --stat f19cfb7807 HEAD` of the file: 966 insertions,
902 deletions.

## 3. Construct list

The plan's in-scope rows (fresh run on `f19cfb7807`), diffs before; after = the gate run (`report.md` "Unsupported constructs",
in-scope U 0):

| Construct | Task | Before (diffs / files) | After | Result |
|---|---|---:|---:|---|
| `unexpected '?' in PropertyDeclaration / ReturnStatement / LocalDeclarationStatement / ExpressionStatement` (null-conditional) | 3 | 85/16, 32/6, 18/3, 1/1 | 0 | closed; what is left of the `'?'` and `':'` rows is C461 (invalid code) and the XPP `METHOD Class:Name` headers of R885/R889 (foreign) |
| `unexpected ':' in LocalDeclarationStatement / PropertyDeclaration / FieldDeclaration` (`GLOBAL::`) | 3 | 32/4, 24/3, 3/1 | 0 | closed; 20 newly visible Q24 lines in the Designer files and C317 (§6.1) |
| `unexpected 'NINT' / 'U' / 'ELEMENT'` (cast operands) | 4 | 16/1, 14/1, 6/1 | 0 | closed (R-b probes, T4) |
| `unexpected 'PTR' / 'SELECT' / 'IIF' / '_DATEVALUE' / 'NEXPRESSION'` | 4 | 1 each | 0 | closed (double casts, `(T PTR) @r`) |
| `unexpected '(' in LocalDeclarationStatement` (C893 tuple types) | 4 | 2/1 | 0 | closed; 1/2 left belongs to R861 (FoxPro `LOCAL a1(10)`, foreign) |
| `unexpected 'OF' / 'DWORD'` (`ARRAY OF INT {5} {…}`, `STACKALLOC`) | 2 | 4/1, 4/1 | 0 | closed |
| `unexpected 'DIRECTORYINFO' / 'SYSTEM'` (LINQ, AWAIT) | 5 | 4/1, 4/1 | 0 | closed |
| `attributes in ConstructorDeclaration / MethodDeclaration` (C677 VO `[ParamArray]`) | 6 | 7/1, 7/1 | 0 | closed; 11 newly visible Q32 lines (§6.1) |
| `unexpected '1' in ClassDeclaration` (R737) | 6 → 7 | 5/1 | 0 | the cause was `END CLASS<TAB>1`, not the IS line (Ruling T6-1); closed by the END-line command text of Task 7 |
| `command (name followed by name/keyword/literal)`, `SET` | 7 | 39/12, 17/2 | 0 | closed (D2 a+); the `command` row's 5 / 4 left is foreign or invalid code |
| `unexpected 'EXAMPLE' in LocalDeclarationStatement`, `unexpected 'GETSET' in PropertyDeclaration` | 7 | 6/2, 1/1 | 0 | closed (file `#xtranslate WITH`, C431 member-level `#command PROPERTY`) |
| `unexpected ',' in ExpressionStatement / ReturnStatement` (`State.prg` file commands) | 7 | 2/1, 1/1 | 0 | closed (in-scope U 0 after Task 7) |

**Left** (169 diffs in 40 constructs, all outside the gate): foreign-dialect 149 (FoxPro `DEFINE CLASS`, `m.x`, `FOR EACH`,
dimensions, XPP `CLASS VAR`/`CLASSFIELD`/`EXPORTEDFIELD`/`INITCLASS`/`METHOD C:M`, Harbour C910 Ctrl-Z, `dumpMembers.PRG` 10, …) and
invalid code 20 (C461 12, `tester.prg` 6, C469 2). The largest rows: `entity: statement or expression at entity level` 23 / 11,
`'.' in LocalDeclarationStatement` 11 / 4, `entity: LOCAL` 10 / 1, `':' in MethodDeclaration` 10 / 2, `entity: DEFINE CLASS` 9 / 7,
`'(' in FieldDeclaration` 9 / 1, `'IN' in ForStatement` 7 / 1. Per-file U/M/V of both classes: `report.md` "Foreign-dialect and
invalid-code files with U, M or V lines".

## 4. Mismatches by cause

### 4.1 Before and after

Joined on the identity (file, area, rule, key, field) of every `Mismatch` row of W4's `report.json.gz` (`sp2-w4`, final-tn, which
equals `w5start`) against the gate run's `report.json.gz`. **Every one of the 2,000 W4 lines is still present**, as an `M` line or as
a frozen `A` line; none disappeared by a parser change.

| Cause | Before W5 | After W5 | → frozen `A` (entries) | Known re-attributed | New |
|---|---:|---:|---:|---:|---:|
| xsparser:Q3/Q12 | 500 | 65 | 435 (97–99 429, 103–105 6) | | |
| xsparser:Q5 | 297 | 297 | | | |
| if-contains | 177 | **0** | 165 (103–105) | −12 (→ Q20) | |
| xsparser:Q66 | 159 | 257 | | | 98 (in-scope 19, foreign 79) |
| unattributed | 121 | 42 | | −104 | 25 (foreign) |
| xsparser:Q14c | 89 | 89 | | | |
| cascade | 75 | 48 | | −32 (→ Q67) | 5 (foreign) |
| xsparser:Q32 | 70 | 95 | | | 25 (R768 14, C677 11) |
| xsparser:Q59 | 69 | 69 | | | |
| xsparser:Q44 | 55 | 55 | | | |
| xsparser:Q24 | 27 | 47 | | | 20 |
| xsparser:Q67 | 10 | 46 | | +32 (from cascade) | 4 (foreign) |
| xsparser:Q26 | 37 | 38 | | +1 | |
| xsparser:Q49 / Q22 | 36 / 32 | 36 / 32 | | | |
| xsparser:Q65 | 20 | 32 | | +2 | 10 |
| xsparser:Q4 | 3 | 29 | 3 (100–102) | +29 (namespace form) | |
| xsparser:Q16 | 18 | 27 | | +9 (split form) | |
| xsparser:Q53 | 22 | 22 | | | |
| xsparser:Q69 (new) | – | 20 | | | 20 |
| xsparser:Q73 (new) | – | 19 | | +3 (blocks form) | 16 (in-scope 12, foreign 4) |
| xsparser:Q48 / Q39 | 16 / 14 | 16 / 14 | | | |
| xsparser:Q71 (new) | – | 14 | | +14 | |
| xsparser:Q20 (first cause) | – | 12 | | +12 | |
| if-region | 12 | **0** | 6 (97–99 3, 103–105 3) | −6 (→ Q21) | |
| xsparser:Q23 / Q40 | 12 / 12 | 12 / 12 | | | |
| xsparser:Q79 / Q81 / Q82 (new) | – | 10 / 10 / 10 | | +10 / +10 / +10 | |
| xsparser:Q14a / Q19 / Q62 | 9 / 9 / 9 | 9 / 9 / 9 | | | |
| xsparser:Q46 | 8 | 9 | | +1 (any type kind) | |
| xsparser:Q50 | 7 | 9 | | | 2 (R737) |
| xsparser:Q27 / Q51 / Q55 / Set( | 8 each | 8 each | | | |
| xsparser:Q54 | 7 | 7 | | | |
| xsparser:Q21 (first cause) | – | 6 | | +6 | |
| xsparser:Q38 / Q42 / Q28 | 6 / 6 / 5 | 6 / 6 / 5 | | | |
| xsparser:Q80 (new) | – | 5 | | +5 | |
| xsparser:Q13 / Q41 / Q52 | 4 each | 4 each | | | |
| xsparser:Q31 (first cause) | – | 4 | | +4 | |
| xsparser:Q74 (new) | – | 4 | | | 4 |
| xsparser:Q15 (END form) / Q68 / Q75 (new) | – | 2 / 2 / 2 | | +2 / +2 / +2 | |
| xsparser:Q47 / Q57 / Q64 | 2 each | 2 each | | | |
| xsparser:Q43 | 1 | 1 | | | |
| **Total** | **2,000** | **1,620** | **609** | 0 (net) | **229** |

Of the 104 `unattributed` lines that got a cause: Q4 namespace form 29, Q71 14, Q79 10, Q81 10, Q82 10, Q16 split form 9, Q80 5,
Q31 4, Q73 3, Q15 2, Q65 2, Q68 2, Q75 2, Q26 1, Q46 1 (Tasks 8 and 10; §5.4, §6.3). The 17 `unattributed` lines left from W4 and
the 25 new ones are all foreign-dialect.

### 4.2 What is left (the push-gate view)

- **In scope**: 1,206 `M` lines, every one `xsparser:*`, 49 causes (`gate.inScopeMismatchByCause`): Q5 297, Q14c 89, Q32 89, Q59 69,
  Q3/Q12 63, Q44 55, Q24 47, Q26 38, Q49 36, Q22 32, Q4 29, Q16 27, Q65 27, Q53 21, Q66 20, Q69 20, Q48 16, Q73 15, Q39 14, Q71 14,
  Q20 12, Q23 12, Q40 12, Q81 10, Q82 10, Q14a 9, Q19 9, Q46 9, Q50 9, Q62 9, Q27 8, Q51 8, Q55 8, Q79 8, Q21 6, Q38 6, Q42 6, Q28 5,
  Q80 5, Q13 4, Q31 4, Q41 4, Q74 4, Q15 2, Q57 2, Q64 2, Q68 2, Q75 2, Q43 1.
- **Foreign-dialect** (frozen, D3): 394 `M` — Q66 237, Q67 46, `unattributed` 42, `cascade` 28 (C667 8 XPP `CLASS VAR`, R835 8, R885 4,
  R889 4, C833 2 / R828 2 `#translate FOR EACH`; Ruling T8-2), Set( 8, Q54 7, Q32 6, Q65 5, Q52 4, Q73 4, Q3/Q12 2, Q47 2, Q79 2, Q53 1.
- **Invalid code** (frozen, D3): 20 `cascade` lines of C461 (Q29 nesting in the crash test).
- **Retired for the gate**: `if-contains`, `if-region` (0 everywhere), `cascade` and `unattributed` (0 in scope); `attributes`,
  `enum`, `member-kind` were retired in W1–W3.

## 5. Runner changes

### 5.1 Scope and gate view (Task 1, final fix wave)

- `CorpusFiles.ProjectDialectFor` (viproj entry of a CompilerTests app; nearest `*.xsproj` `<Dialect>` of a runtime file, listed in
  its `<Compile Include>`; null for a file in no project), `CorpusScope` / `scope.json` (5 entries: `XSharp.VFP.UI/FoxProClassMembers/**`
  foreign; C461, C469, C861, `Applications/Tester/Prg/tester.prg` invalid code, exact paths), `ScopeClass`, `GateView`; every diff and
  oracle row carries `scope`; `report.json` has the `gate` object, `report.md` the section "Gate view"; `--scope`, `--gate`.
- New failures of every run: an invalid-code file whose oracle verdict is not error/error, a scope entry that matches no corpus file
  (Ruling P1: the universe is the whole corpus also for explicit-list runs, fix round 1).
- Final fix wave (Important 1): `GateView.Pass = CriteriaPass && OracleRan && !Partial`; `verdict` is `PASS`, `FAIL`,
  `FAIL (no oracle: Gate C1 not judged)` or `PARTIAL (--files: not the whole corpus)`; `--gate` with `--no-oracle` or `--self-check`
  is a usage error (exit 2); an explicitly given but missing `--scope` file is a setup error (exit 2).
- "Command lines" table (Task 7): first word, rule word yes/no, lines, files, in-scope lines (§8.1).

### 5.2 Three allowlistable facts (Task 8, `OldFacts.cs`)

| Fact (`when` name) | Quirk | Definition |
|---|---|---|
| `oldStopAtEof` | Q3/Q12 | old `span.stop` ≥ offset of the last non-blank character, and that line is not an `#endregion`/`#endif`/`#include` line |
| `oldStopPastParentEnd` | Q4 | the member starts before and its old stop lies at or after the first non-blank character of the line of the parent type's last END token (fix round 1: start before the END line, so C653/C660's members declared behind END CLASS are not taken) |
| `oldStopInExcludedCode` | Q20 | the old end line is excluded code, or an `#endif` line whose last non-blank line above is excluded, and the excluded code follows the entity's last active token; "excluded" is the preprocessor's verdict through the internal `XsIdeAdapter.PreprocessedText` (Ruling T8-1); a type with later old members is not the fact (cause-only type form) |

### 5.3 Allowlist entries 97–105 and the harness

`allowlist.json` 97 → 106 entries; entry 82 `\]$` → `\]\z` (behaviour unchanged, pinned). `oracle-allowlist.json` stays empty.

| Entries | `when` | Fields | Kinds and matches (X = Y, harness) |
|---|---|---|---|
| 97 / 98 / 99 | `oldIsLastEntity`, `oldStopAtEof` | span.stop / endLine / endColumn | 144 each: Method 135, Assign 6, Delegate, Destructor, Procedure 1 each |
| 100 / 101 / 102 | `oldStopPastParentEnd` | same | 1 each (R890 `Foo|Method|Bar|0`) |
| 103 / 104 / 105 | `oldStopInExcludedCode` | same | 59 / 59 / 56: Function 13, Constructor 7, Field 11, Method 11 (10), Property 5 (4), VODLL 4, Assign 2, Using 2, VOGlobal 2, Destructor 1, VODefine 1 (not 105) |

Harness formulas `q3_eof`, `q4_line`, `q20` (the last computed from the source text and the new dump, independent of the
preprocessor). The standing harness on the gate run (`when-entries-confirmed.txt`): **exit 0**, `total X 11455  Y 11418 (known
exceptions 37, not confirmed 0)`, no `gone` line (W4: X 10,726, Y 10,689). The 37 known exceptions are unchanged.

### 5.4 Cause rules (`CauseAttributor.cs`)

Order after Task 8: Q41/Q38 → **Q67 behind a stray END** → cascade → Q34 → **Q20 / Q75 / Q3/Q12 (EOF) / Q21** → if-region → the quirk
rules (Q4 with `oldStopPastParentEnd`, **Q69**, **Q68**, **Q71**) → enum → cascade → if-contains → **ResidueQuirk** (Task 10) →
unattributed. Each new rule has a positive and a negative test in `CauseAttributorTests`.

| Cause | Task | Rule (mechanism check) |
|---|---|---|
| Q66 ordering | 7 | the old command block must start between the block's token and the new child of the lost index (for `closed`: in front of the last new child) |
| Q65 return type | 7 | a typeName diff when a parameter's run-on default holds `) AS <new type>` |
| Q73 | 7 | MissingInNew of an old Structure whose start line is a `COPY STRUCTURE` line, and the span ends of the entity before it |
| Q74 | 7 (Ruling T7-1) | a PP_text block's `children[i]` none → `PP_endtext` / `closed` false → true when the line before the ENDTEXT ends with `;` |
| Q67 before cascade | 8 (W4 Ruling T9-6) | orphan Missing/Extra pairs behind a type closed by a stray END line: 36 lines (CopyToTests 12, CursorToXmlTests 24; W4 said 32) |
| Q20, Q75 | 8 | span end with `oldStopInExcludedCode` or the type-header form; `(Global Scope)` of a file whose code is all excluded (Q20, 9) or that has no code (Q75, 2) |
| Q21 | 8 | xmlComments / startOfXmlComments diff whose new doc start lies above the old start with an excluded line between |
| Q68, Q69, Q71 | 8 (Ruling T8-0) | an unclosed old Global block on a `GLOBAL ::` line; tuple types (`^(TUPLE\s*)?\(.*,.*\)$`) in parameters, return types and locals; a Locals ExtraInNew on a LOCAL/VAR line with an OUT word |
| tightening | 8 | Q14a USING form header-only; Q5 EOF form new end not before the last child; Q16 cut form inside an unclosed bracket; Q50 source check; Q53 `CATCH [TO] name`; Q62 the type's namespace prefix; Q41/Q42/Q43 test gaps (no corpus line moved) |
| Q4 namespace form, Q79, Q73 blocks form, Q80, Q15 END form, Q31, Q81, Q26 file-wide form, Q46 any type kind, Q82, Q16 split form | 10 | §6.3; Q16 split form requires an open bracket before the comma (fix round 1) |
| Q80 mechanism | FF (Important 2) | the entity's name (≥ 4 characters) must be a standard-header `#translate` word or its abbreviation (`XsIdeAdapter.IsStandardHeaderTranslateWord`); the five DBOrderSpec lines stay Q80 |

## 6. Accepted entries and residue

Every new or changed entry of the Task 10 review run was reviewed by class (every line of the small classes, samples of the large
ones against the source, the Task 2–9 reports for where each class comes from); the 240 files were then accepted one by one (T10
§2, §4). The per-file list with entries and reasons is `accepted-files.tsv`.

### 6.1 New `M` lines (229)

| Scope | Cause | Lines | Files and finding |
|---|---|---:|---|
| in-scope | Q32 | 25 | R768 14 (the `nInt` keyword parameter, visible since the casts of Task 4), C677 11 (`[ParamArray] s AS STRING[]`, Task 6): XsParser loses the rest of the header |
| in-scope | Q24 | 20 | C317 and the Designer `ResourceManager`/`Culture` properties: XsParser keeps `GLOBAL` of a `GLOBAL::` type (Task 3) |
| in-scope | Q69 | 20 | C893 tuple types and designations (Task 4) |
| in-scope | Q66 | 19 | C899 16, C897 2, R833 1: old UDC_KEYWORD / SET blocks (Task 7) |
| in-scope | Q73 | 12 | C829, C831, C897: `COPY STRUCTURE` is a STRUCTURE entity for XsParser (Task 7) |
| in-scope | Q65 | 10 | `Array.prg` AScan/AScanExact: the default `NIL IN USUAL) AS DWORD` runs on (Task 7) |
| in-scope | Q74 | 4 | C947, R934: ENDTEXT behind a continuation (Ruling T7-1) |
| in-scope | Q50 | 2 | R737 `PUBLIC x := 512 IS DWORD`: ANTLR and the new parser read an IS expression, XsParser cuts at IS |
| foreign | Q66 | 79 | VFP.Tests SetDateCommandTests 45, TallyTests 8, MiscTests 6, ReplaceScopeTests 3, FileVersionTests 3, C726/C987 4 each, … |
| foreign | unattributed | 25 | FoxPro `TEXT TO … TEXTMERGE` blocks (C726, C728, R683, R709, R926), the `Value` locals of old SET accessor blocks, R835/R895 locals, C667 XPP `CLASS VAR` |
| foreign | cascade / Q73 / Q67 | 5 / 4 / 4 | C667 4 and R889 1; C913 COPY STRUCTURE; CopyToTests stray END METHOD |

### 6.2 Frozen `A` lines (731 new, 4 changed, 2 fixed)

| Entries | Lines | Finding |
|---|---:|---|
| 97–99 (Q3/Q12 EOF) | 432 (in-scope 336, foreign 96) | the former `M` lines of Task 8 plus members whose bodies parse now; harness X = Y |
| 103–105 (Q20) | 174 | Task 8; harness X = Y |
| 82 (Q34) | 91 (in-scope 86, foreign 5) | `customAttributes` with leading trivia, compared now because the members parse (`?:` properties in VFP.UI, `Set.prg`, `Usual.prg`) |
| 100–102 (Q4) | 3 | R890 `Bar` |
| 77/78 (Q19), 67/68 (Q17) | 14, 10 | Designer `global::` properties, C317, ArrayBase Swap |
| 45/50/55 | 3 | R737 Field x: last entity to EOF; `END CLASS<TAB>1` is no END for XsParser (Q15) |
| 46/51/56 | 3 | invalid-code C861 Function Start |
| 66 | 1 | foreign C987 `Value` local of a `SET(` block |
| **changed** 58/60 (Q4) | 4 | R752 `Foo` and R768 `DoSomethingWithDouble`: the new end is the last statement line now (the tuple RETURN and the cast RETURN parse since Task 4); checked against the source |

Unsupported+ 1: R709 (foreign) `entity: END DEFINE` 0 → 4 — the same 4 diffs, now in the FoxPro ENDDEFINE region instead of the
command region of the `TEXT TO … TEXTMERGE` line, which is a supported text block since Task 7. **V**: no new or changed line; 192
fixed (190 in part 1, C373 and R902 in part 2).

### 6.3 Residue (85 lines, `residue.tsv`)

Every in-scope `M` line without an `xsparser:*` cause after Task 8 (82 `unattributed`) and every in-scope `V` line (3), one by one,
with file, key, field, finding and outcome (T10 §3):

| Outcome | Lines | Files and mechanism |
|---|---:|---|
| Q4, namespace form | 29 | C116, C149, C167, C407, C414_helper, C560, C625, C774, State.prg 3 each; TestData.prg 2: a memberless class, last entity of its BEGIN NAMESPACE, ends at the END NAMESPACE line's EOS (WithEnd across the END line, XsParser.prg:250-268) |
| Q82 (new) | 10 | C890 2, R909 2, VFP.UI CommandGroup 2, OptionGroup 2, Page 1, PageFrame 1 |
| Q81 (new) | 10 | FptHeaders 2, R892 2, UpdatePrg 2, StringFunctions 4 |
| Q16, split form | 9 | NtxOrderNavigate 8, Xml.prg 1 (`IIF(c, nRes > 0, nRes < 0)`: XsParser's `>` closes the nesting, the comma starts a declarator) |
| Q79 (new) | 8 | C431 (`#command PROPERTY … GETSET … => …;; PROPERTY …;; GET;; …`) |
| Q80 (new) | 5 | DBOrderSpec.prg (`PROPERTY __DBF …`) |
| Q31 (first cause rule) | 4 | C556 `EXPORT UNSAFE FIXED DIM buf[n]` |
| Q73, blocks form | 3 | C831 (the STRUCTURE entity of `COPY STRUCTURE TO` takes the END IF) |
| Q15, END form | 2 | R737 `END CLASS<TAB>1` |
| Q26, file-wide form | 1 | R930 `NAMESPACE Test` popped by `FUNCTION Start` (Ruling T10-3) |
| Q46, any type kind | 1 | unsafe.prg `CLASS VOBitmaps` behind an END-less VOSTRUCT |
| V fixed in Task 10 | 1 | C623 `List<STRING> AS …`: AS is a generic-name follower now |
| V fixed by node-shape changes | 2 | C373 `EXPORT LOCAL` (Ruling T10-1), R902 comma-separated expression statement (Ruling T10-2) |

### 6.4 Review

No line was found where the new parser or the adapter is wrong (T10 §2), so every file was accepted; the two V lines that needed
node shapes went to the controller (Rulings T10-1, T10-2) instead of an oracle-allowlist entry, because ANTLR is right on both.

## 7. Oracle

Gate run, 2,358 files (`report.md` "Oracle"):

| ANTLR | New parser | Files (W4) |
|---|---|---:|
| ok | ok | 2,225 (2,033) |
| ok | error | **1** (193) |
| error | ok | 0 (0) |
| error | error | 132 (132) |

Disagreements 1 = the frozen foreign-dialect `V` line C970; allowlisted 0. First-error ordinals of the 132 error/error files: equal
96, different 36, one side only 1 (W4: 87 / 45).

### 7.1 By the new parser's first diagnostic

`oracle-first-diagnostic.txt` (the grouping script reproduces W4's counts from W4's `report.json.gz`):

| First diagnostic | Files after W5 (W4) | Closed by |
|---|---:|---|
| XS1003 `'identifier' expected` | 0 (116) | typed literal arrays (Task 2: 92 of the 116 files in the smoke), generic member calls, `::Pos`, `:&fld`, `obj.&prop` (Task 3), C507 omitted element (Task 5), C677 (Task 6), C623 (Task 10) |
| XS1003 `')' expected` | **1** (31) | casts, paren lists, `?:` and `global::` in arguments (Tasks 3–4); left: C970 (FoxPro `.:MaxValue`, foreign-dialect) |
| XS1073 unexpected `?` | 0 (24) | Task 3 |
| XS1073 unexpected `:` | 0 (2) | Task 3 |
| the one-file rows (`|` expected, `(`, `,`, AFIELD, CTYPE, DBINFO, DIRECTORYINFO, DWORD, EXPORT, IIF, LI, NINT, OBJECT, ODW, OF, OITEM, OWND, SELF, SYSTEM, VALUE) | 0 (20) | Tasks 2–7, 10 (`EXPORT` = C373, `,` = R902) |
| **Total** | **1** (193) | |

By scope at the start: in-scope 189, foreign 4; after: foreign 1.

## 8. Decisions and their effect

### 8.1 D2 (a+): UDC lines checked against the rule words (Task 7)

- `XsCommandWords` collects the first match words of the `#command`/`#xcommand`/`#ycommand` and `#translate`/`#xtranslate`/`#ytranslate`
  rules of the standard header (cached per header path and last write time, weak per-`SourceText` fast path), the includes and the
  file's active directive lines; lookup as the preprocessor's (`#command` words by their first four characters and as a dBase
  abbreviation of at least four; `#x…` in full). Empty in Compiler mode.
- Ide mode: a UDC line that no rule word accounts for gets XS9002 "unknown command" and stays Unsupported; with a word it is a
  supported `UdcStatement` (member level: `UdcMemberDeclarationSyntax`); a one-line statement or member with a reported error on a
  line a rule word accounts for is re-read as opaque; text-block words take their raw lines to ENDTEXT (or a member boundary); END
  lines whose keyword is a command word keep their tail as `CommandTextTrivia` (R737). Known without a word: `DO name WITH`, the Ide
  `CLASS{…}` line, a bare `UNTIL`. Stray CATCH/FINALLY/RECOVER lines get the XS9002 (ruling R-a).
- Effect: in-scope U 68 → 0; Unsupported decreased in 95 files. The command-lines table of the gate run: **798 supported lines under
  61 rule words** (in-scope 343; SET 80, GO 66, `@` 63, CREATE 55, REPLACE 46, SELECT 41, …) and **191 unknown-command lines under 20
  first tokens** (in-scope 2: C122 `* comments here`, C907 `,`, both ANTLR error/error; the rest FoxPro/XPP: INSERT 63, DIMENSION 45,
  SCATTER 18, `&&` 17, …).
- Cost: in-binary A/Bs on the same build put the word collection within noise for the full parse (−0.59 %, −0.15 %) and at most
  +0.05 ms for the incremental p95 (T7). The Task 7 bench itself is not comparable (§10.3).
- Remaining gap (§11): only the first match word is checked; the exact form is D2 (b), its own Phase 1 step.

### 8.2 D3 (a): scope classes (Task 1)

Gate A and Gate C1 apply to the 2,187 in-scope files (spec §2.1 amended); foreign-dialect (project dialect FoxPro, XBasePP, XPP,
Harbour, or a listed path: 167 files; T1 found 167, not the plan's 166, because `R701 FoxPro MemberAccess` has a space in its folder)
and invalid-code (4 listed files, valid only while the oracle says error/error) keep their frozen lines. Counts in §1.

### 8.3 D4 (a): the perf step after W5

T11a measured four interleaved runs with an EcoQoS watcher (§10): net48 aggregate p95 at most 2.215 ms (limit of the stop rule
5 ms), the largest new-parser per-document p95 3.878 ms (limit 10 ms). **The stop rule is not triggered**; the perf step stays after
W5 with the list of §16.

### 8.4 Plan rulings R-a, R-b, R-c

- **R-a**: CATCH/FINALLY/RECOVER stay non-names in Ide mode; under D2 (a+) such a stray line carries an Ide-mode XS9002 (Task 7).
- **R-b**: every ambiguous cast shape was probed with `XsOracle` (the T4 probe table; LL and SLL where it mattered); the new parser
  follows ANTLR's verdict and tree shape, including the surprising ones of Ruling T4-1 (§11).
- **R-c**: implemented as "memvar option at the block start **and** at the statement" (Ruling T6-3), because ANTLR's verdict on probe
  d03 needs both.

## 9. Quirks, node shapes, goldens and fixtures

### 9.1 New quirks (catalogue R1 appendix B, R2 §8, W0 §4.1, W1 §8.1, W2 §8.1, W3 §8.1, W4 §9.1)

| Quirk | Description | Source | Evidence | Decision |
|---|---|---|---|---|
| **Q68** (Task 3) | the expression statement `GLOBAL::System.Console.WriteLine()` opens an unclosed `Global` block | XsParser.ParseBlock looks only at a line's first keyword; GLOBAL is a start keyword of XFormattingRule | fixture `member_access.prg` (fixture-allowlist 383); corpus R925 2 `M` | not reproduced (R18); cause `xsparser:Q68` (Task 8, Ruling T8-0) |
| **Q69** (Task 4) | no tuple types and no designations: behind AS/REF no type at `(` (USUAL / OBJECT) or TUPLE as the type name, so return type, later parameters and the rest of SourceCode are lost; a designation line gives one nameless local | XsParser type reading | fixture `casts_tuples_q69.prg` (18 entries); corpus C893 20 `M` | not reproduced; cause `xsparser:Q69` (Task 8) |
| **Q70** (Task 5) | a local's initializer ends at the first AS, IS or `,` outside brackets also inside a LINQ query; the second ordering becomes another implied local | `ParseExpressionAsTokens`, XsParser.prg:2790-2816 | fixture `queries_await_q70.prg` (4 entries); no corpus line (checked in Task 8) | not reproduced; fixture entries |
| **Q71** (Task 5) | a statement line holding an OUT token anywhere is read only for inline OUT locals, so its LOCAL/VAR local is lost (`VAR byRef := { a REF INT, b OUT INT => … }`, `VAR x := F(a, OUT VAR y)`) | `XsParser.ParseStatement` / `ParseForInlineLocals`, XsParser.prg:3013 (the path of W4's Q58) | fixture `queries_await_q70.prg` (1 entry); corpus 14 in-scope `M` (OOP 3, PropertyContainer 3, XMLFunctions 2, AdsColumn 2, TestDBF 2, ADSIndex 1, CdxOrderBagList 1; found in Task 8) | not reproduced; cause `xsparser:Q71` |
| **Q72** (Task 6) | a parameter default holding a multi-line block lambda ends the parameter list at the lambda's EOS: that parameter is USUAL, the later ones are lost | parameter list read line by line | no fixture, no corpus line; pinned by `IdeAdapterTests.DefineAndDefault_WithMultiLineBlockLambda` | not reproduced; the adapter cuts the default and SourceCode at the first line as XsParser (W4 Ruling T7-3) |
| **Q73** (Task 7) | `COPY STRUCTURE [EXTENDED] TO x …` is a STRUCTURE entity named TO / EXTENDED that ends the entity around the line (in front of a class it becomes its parent); blocks form: the entity start clears the block stack, so an IF around it loses its END IF | `XsParser.IsStartOfEntity` reads the token behind the command word; XsParser.prg:324 | fixture `udc_lines.prg` (4 entries); corpus 19 `M` (in-scope 15: C829, C831, C897; foreign 4) | not reproduced; cause `xsparser:Q73` (blocks form Task 10) |
| **Q74** (Task 7, Ruling T7-1) | an ENDTEXT behind a line continuation is not seen, the `PP_text` block stays open | XsParser text-block handling (the compiler's text mode ends there) | `IdeAdapterTests.TextBlocks_ArePpTextBlocks`; corpus C947, R934 4 `M` | adapter follows the compiler; cause `xsparser:Q74` |
| **Q75** (Task 8) | a file without entities gets a `(Global Scope)` Namespace entity | XsParser.prg:437-446 | corpus `PrinterEvents.prg`, `XObject.prg` (comment-only) 2 `M` | not reproduced; cause `xsparser:Q75` |
| **Q76** (Task 9) | the Namespace of a local function in a member whose name is a dialect keyword has `@@` in front (`Holder.@@Exit`) | FullName through `XLiterals.EscapeName` | fixture `local_functions_q76_q77.prg` (2 entries) | not reproduced (Core keywords pinned) |
| **Q77** (Task 9) | the parent of a local last entity is climbed at most twice: with three nested local functions the wrong entity is ended | XsParser end-of-entity climb | same fixture (6 entries) | not reproduced |
| **Q78** (Task 9) | `_DLL` parsing never checks the `:`; the next two tokens are taken as colon and DLL name | `XsParser.ParseVODLL` | fixture `vo_dll_nocolon.prg` (1 entry) | not reproduced |
| **Q79** (Task 10) | the blocks pass reads the result text of a `#command`/`#translate` directive as statements (PROPERTY, GET, SET, IF open blocks on directive lines) | XsParser blocks pass | corpus C431 8 in-scope `M` (10 in all) | cause rule `IsDirectiveResultBlock` |
| **Q80** (Task 10) | a member line whose name token is a UDC keyword for the VS preprocessor (a ≥ 4-character abbreviation of a standard-header `#translate` word, `__DBF` of `__DBFIELDS__`, `src/Common/dbcmd.xh:23`) is no entity start; the line is a statement of the previous member | VS preprocessor UDC marking + `IsStartOfEntity` | corpus DBOrderSpec.prg 5 `M`; probes p1/p2 (`__DB`, `__DBF` no entity; `__DBFX`, `__ABC`, `_DBF`, `DBF` entities) | cause rule `IsReadAsStatement`; the mechanism check was added in the final fix wave (Important 2) |
| **Q81** (Task 10) | texts come from token texts: number literals lose `_` separators (`10_000` → `10000`), doubled quotes collapse; a local's end column drops the last token's loss | XsParser text building from VS lexer token texts | corpus 10 `M` in 4 files | cause rule `IsLexerTokenText` |
| **Q82** (Task 10) | the end column of an entity ending on a line with `;` statement delimiters is lower by each `;` and its following blanks | XsParser end column | corpus 10 `M` in 6 files; probe p4 | cause rule `IsEndColumnBehindDelimiters` |

Next free: **Q83**. Existing quirks with new forms or first causes: Q4 namespace form, Q15 END form (R737), Q16 split form, Q20
(cause and type form, WinNT `_winRTL_CRITICAL_SECTION`), Q21 (cause), Q26 file-wide form (Ruling T10-3), Q31 (first cause rule),
Q32 (the C677 bracketed-string form, T6), Q46 any type kind, Q65 (lost return type), Q66 (ordering; `PP_TEXT` taken out again by
Ruling T7-1), Q61 (golden evidence, `local_functions_q61.prg`), Q3 (`vo_arrays_typed.prg`), Q6 and Q4 (`udc_lines.prg`).

### 9.2 Node shapes and kinds

New kinds (sequential per range, W4 Ruling P1; `git diff f19cfb7807 HEAD -- XsSyntaxKind.cs`), 24 in all:

| Task | Kind (number) | Node and slots |
|---|---|---|
| 2 | StackAllocExpression 1226 | `StackAllocExpressionSyntax`: StackAllocKeyword, Expression |
| 3 | ConditionalAccessExpression 1227, MemberBindingExpression 1228, ElementBindingExpression 1229 | `ConditionalAccessExpressionSyntax` (Expression, QuestionToken, WhenNotNull); `MemberBindingExpressionSyntax` (OperatorToken, Name: ExpressionSyntax); `ElementBindingExpressionSyntax` (OpenBracketToken, Arguments, CloseBracketToken) |
| 4 | TupleExpression 1230, DeclarationExpression 1231, TupleType 1311, TupleTypeElement 1312 | `TupleExpressionSyntax` (TupleKeyword, OpenBraceToken, Arguments of `AnonymousMemberSyntax` (Ruling T4-2), CloseBraceToken); `DeclarationExpressionSyntax` (Keywords, OpenParenToken, Variables of `VariableDeclaratorSyntax`, CloseParenToken); `TupleTypeSyntax` (TupleKeyword?, OpenParenToken, Elements, CloseParenToken); `TupleTypeElementSyntax` (Identifier?, AsKeyword?, Type) |
| 5 | QueryExpression 1232, FromClause 1233, QueryBody 1234, LetClause 1235, WhereClause 1236, JoinClause 1237, OrderByClause 1238, Ordering 1239, SelectClause 1240, GroupClause 1241, QueryContinuation 1242, AwaitExpression 1243, OmittedExpression 1244 | the `linqQuery` nodes (abstract `QueryClauseSyntax`, `SelectOrGroupClauseSyntax`; JoinInto folded into `JoinClauseSyntax`); `AwaitExpressionSyntax` (AwaitKeyword, Expression); `OmittedExpressionSyntax` |
| 6 | OmittedExpressionToken 991 (special token) | the zero-width, non-missing token of `OmittedExpressionSyntax` |
| 7 | UdcMemberDeclaration 1057, CommandTextTrivia 909 | `UdcMemberDeclarationSyntax` (Statement: `UdcStatementSyntax`); a trivia kind for the command text behind an END line |

Next free: declarations 1058, statements 1145, expressions 1245, types 1313, special 992, trivia 910 (T10 §9).

Changed shapes:

- `LiteralArrayExpressionSyntax` (Task 2): + `LessThanToken?`, `ElementType?`, `GreaterThanToken?` in front of the open brace.
- `ArrayRankSpecifierSyntax.CloseBracketToken` optional (Task 2, **Ruling T2-1**): the VO bracketed-string rank `[]` behind `>`.
- `ObjectCreationExpressionSyntax.Type` (Task 2): may be an `ArrayTypeSyntax` / `ArrayOfTypeSyntax` (`DWORD[]{10}`,
  `ARRAY OF INT {5} {…}`; before W5 an `ObjectCreation` over an `ElementAccess`); no slot change. The `][` separator of `x][y` is one
  merged RBRKT token (**Ruling T2-3**, no node change).
- `MemberAccessExpressionSyntax.Name`, `ImplicitMemberAccessExpressionSyntax.Name` (and the new `MemberBindingExpressionSyntax.Name`)
  are `ExpressionSyntax` (Task 3, **Ruling T3-2**): a name, a `GenericNameSyntax` or the AMP macro.
- `ParenthesizedExpressionSyntax.Expression` → `Expressions` (separated list; Task 4).
- `LambdaExpressionSyntax.Body` → `Expressions`; `LambdaParameterSyntax` + `Modifier?`, `ConstKeyword?`;
  `CodeblockExpressionSyntax.Parameters` `NameExpressionSyntax` → `LambdaParameterSyntax` (Task 5, **Ruling T5-3**); the forked
  generator handles field-less nodes (**Ruling T5-1**).
- `AttributeListSyntax.CloseBracketToken` optional (Task 6: the VO `[ParamArray]` bracketed string); `OmittedExpressionSyntax` gets
  the slot `OmittedExpressionToken` (Task 6).
- `FunctionDeclarationSyntax` (behind `InitExitClause`) and `MethodDeclarationSyntax` (behind `ClassName`) + `ExportKeyword?`,
  `LocalKeyword?`, `DllExportKeyword?`, `DllExportName?` (**Ruling T10-1**, `vodummyclauses`); the adapter's SourceCode ends in front
  of them (`HeaderEnd`).
- `ExpressionStatementSyntax.Expression` → `Expressions` (separated list, XSharp.g4 699; **Ruling T10-2**); every existing statement
  is a one-element list; 40 test uses changed to `.Expressions.Single()`.
- Readings that changed without a slot change (Task 4, R-b): `(a)(b)` is a cast (W1: call), `(INT):x` / `(INT).x` a cast of an
  implicit member, `(INT) n++` is `Postfix(Cast)`, `VAR (a, b) := f()` a designation (W1: call assignment), `Tuple{…}` with elements a
  tuple expression; `(INT PTR) -1` and `(INT PTR) <INT>{…}` are errors as for ANTLR.

`TreeDump.Shape`, `TestTrees`, `NodeModelTests` and the hand-written factory calls were updated in the task that changed a node;
`XsIncrementalParser.WithMembers` needed no change (no type-member slot changed).

### 9.3 Goldens and fixtures

Every regeneration (all goldens, the `IdeGoldenTests` header procedure) left the existing goldens byte-identical except
`oracle_gap.old.json` (offsets only: Task 2 moved the fixture's gap to a LINQ query, Task 5 to the prefix range `? a[..2]`, W3
Ruling T3-2). New fixtures with goldens (49 → **61**): `arrays_typed.prg`, `vo_arrays_typed.prg` (T2); `member_access.prg` (T3);
`casts_tuples.prg`, `casts_tuples_q69.prg` (T4); `queries_await.prg`, `queries_await_q70.prg` (T5); `udc_lines.prg` (T7);
`local_functions_q61.prg`, `local_functions_q76_q77.prg`, `vo_dll_nocolon.prg`, `vo_structs_nameless.prg` (T9). Task 10 regenerated
all 61 into the scratchpad: byte-identical.

`fixture-allowlist.json` 380 → **439** (+59): Task 2 3 (Q3), Task 3 1 (Q68), Task 4 18 (Q69), Task 5 5 (Q70 4, Q71 1), Task 7 11 (Q6 3,
Q4 3, Q73 4, Q66 1), Task 9 21 (Q61 9, Q77 6, Q4 3, Q76 2, Q78 1). `expected-unsupported.json` 49 → 61 entries; all empty except
`vo_structs_nameless` (3 Unsupported entries: a nameless VOSTRUCT/UNION is skipped by the new parser, XsParser reads its MEMBER lines
as parentless fields).

## 10. Cost

### 10.1 Procedure

Release builds, `XSharp.Syntax.Bench.exe --all --net48 --seed 4711`, four runs interleaved before1, after1, before2, after2 (02:23–
04:49), each pinned with `start /affinity FFFF`, nothing else on the P-cores. An EcoQoS watcher on the E-cores opted every process of
the bench tree out of EcoQoS and pinned the `XsParserBaseline.exe` children from 0xFFFFF to 0xFFFF (T11a §2). Before: the scratch
worktree at `f19cfb7807` (the W4 final code, removed and pruned afterwards); after: `146856c230`. Bench and XsParser sources are the
same on both sides (`git diff --stat f19cfb7807 146856c230` shows no change under `XSharpSyntax.Bench` or `src/VisualStudio`).
Evidence: `bench-before.json` = before1, `bench-after.json` = after1 (its aggregate equals the after median).

### 10.2 Numbers

| Measurement | before1 | after1 | before2 | after2 | median before | **median after** | W4 after |
|---|---:|---:|---:|---:|---:|---:|---:|
| **net48 incremental p95 with diagnostics, aggregate (Gate 0)** | 2.037 | 2.215 | 1.979 | 2.214 | 2.008 | **2.215** | 2.090 |
| net48 `WithChangedText` p50 / p95 (median) | | | | | 0.164 / 1.577 | 0.167 / 1.546 | 0.162 / 1.617 |
| net48 diagnostics only p50 / p95 (median) | | | | | 0.025 / 0.147 | 0.0030 / 0.142 | 0.025 / 0.150 |
| net48 edits over 10 ms (with diagnostics) of 2,000 / edits with a GC (median) | | | | | 45 / 90.5 | 46.5 / 95.5 | 42 / 91 |
| net48 per document with diagnostics p95: concat-core | 1.766 | 1.864 | 1.860 | 1.883 | 1.813 | 1.873 | 1.788 |
| net48 per document with diagnostics p95: concat-vo | 3.252 | **3.878** | 3.347 | 3.500 | 3.300 | 3.689 | 3.288 |
| net48 per document `WithChangedText` p95: concat-core | 1.609 | 1.481 | 1.562 | 1.468 | 1.586 | 1.474 | 1.519 |
| **net48 per document `WithChangedText` p95: concat-vo (no diagnostics)** | 2.681 | 3.438 | 1.027 | 3.008 | 1.854 | **3.223** | **2.824** |
| net9 per document p95 / with diagnostics: Core 10k (median) | | | | | 0.776 / 0.931 | 0.869 / 0.897 | 0.776 / 1.319 |
| net9 per document p95 / with diagnostics: VO 10k (median) | | | | | 0.468 / 0.627 | 0.518 / 0.561 | 0.465 / 0.528 |
| net9 real-corpus 10k p95 / with diagnostics (median) | | | | | 0.714 / 0.801 | 0.697 / 0.805 | 0.666 / 0.718 |
| **full parse new parser, net48 (ms)** | 3,485 | 3,375 | 3,472 | 3,419 | 3,478 | **3,397** | 3,320 |
| **lex + XsParser, net48, same run (ms)** | 11,174 | 10,282 | 10,952 | 10,268 | 11,063 | **10,275** | 9,933 |
| full parse new parser, net9 BenchmarkDotNet (ms) | 2,034 | 1,903 | 2,016 | 1,876 | 2,025 | 1,890 | 1,831 |
| ANTLR + transform, net9 (ms) | 75,044 | 74,431 | 75,241 | 73,867 | 75,143 | 74,149 | 71,831 |
| `codeAnalysisLoadMs` | 288.9 | 248.9 | 259.7 | 249.9 | 274.3 | 249.4 | 208.1 |
| net9 fallbackShare (real corpus) | 0.0095 | 0.0095 | 0.0095 | 0.0095 | 0.0095 | 0.0095 | 0.0095 |
| bench runtime (s) | 2,201 | 2,159 | 2,204 | 2,155 | 2,203 | 2,157 | 2,084 |

**Gate 0** (spec §2.1 item 3): incremental p95 2.215 ms < 10 ms; full parse 3,397 ms ≤ lex + XsParser 10,275 ms. **Pass.** **D4 stop
rule**: largest after-run aggregate 2.215 ms (limit 5 ms); largest new-parser per-document p95 of all ten per-document fields in all
four runs 3.878 ms (after1, net48 concat-vo with diagnostics; limit 10 ms). Only the old editor path (XsParser, reference only) is
above 10 ms: concat-core 525–623 ms, concat-vo 124–129 ms. **Not triggered.**

Consistent before → after shifts, both pairs in the same direction and far below the limits: net48 aggregate +0.18 / +0.24 ms (within
W4's stated run-to-run spread of about 0.3 ms), concat-vo with diagnostics +0.63 / +0.15 ms, full parse net48 −110 / −53 ms, lex +
XsParser −0.9 / −0.7 s (the old parser in the same process: an environment effect). **Recorded, not analysed:** the net48 concat-vo
document without diagnostics is 3.438 / 3.008 ms after (median 3.223; W4 2.824), above its paired before runs both times
(+0.76 / +1.98 ms), while the before side itself measured 2.681 and 1.027 ms in the same session — a swing of up to 1.7 ms for the same
code. It belongs to the D4 perf step.

Outcomes (net48 keystroke runs, 2,000 edits), identical in all four runs and to W4: IncrementalMember 1,654, IncrementalMemberRange
227, Incremental 78, IncrementalRange 22, PreprocessorTrivia 18, NoContainingEntity 1. In every run `XsParserBaseline` reports the known
failed file `C431.prg` (NullReferenceException in XsParser, as in W1–W4).

### 10.3 Measurement caveat

The `XsParserBaseline` child process of the bench did not inherit the P-core affinity in W4's and Task 7's runs (ledger, Task 11a
partial hand-back); the ledger names it the likely cause of Task 7's doubled numbers (Release net48 aggregate **5.364 ms**, lex +
XsParser 20,853 ms vs W4's 9,933, ANTLR ×1.9, while the BenchmarkDotNet full parse of the new parser was unchanged, 1,831 → 1,845 ms;
T7, Ruling T7-2). The W5 final runs pin it through the watcher. Its coverage was incomplete in two places (T11a concern 2): two
short-lived `XsParserBaseline.exe` children at run ends exited before the watcher could open them, and a third got the EcoQoS opt-out
but no affinity pin; all long-running children were pinned within about 1 s of their start. The two sides' `XSharp.VSParser.dll`
builds differ in MD5 but not in size or source (each tree built its own copy); this touches only the reference columns.

## 11. Known gaps and deliberate deviations

**Parked by the final review** (the process allows one fix wave; none occurs in the corpus, the gate is unaffected):

- **`default(T[])` / `NULL(T[])`** give ANTLR ok / new error: the typeof/sizeof type-operand exemption of Ruling F-5 does not cover
  DEFAULT and the NULL literal invocation (XSharp.g4 933/949 take a datatype). A regression of the final fix wave's Minor 7 fix.
  **Fixed after the report** (follow-up commit on top of `83615050cc`): the type-operand exemption now covers `default(…)` and
  `NULL(…)`; four oracle cases in `OracleTests.DesignationAndElementAccess_AgreeWithAntlr` (RED 3 → GREEN), suite 10,550 green,
  gate run unchanged (verdict PASS, no line moved).
- `typeof(List<INT>[])`: ANTLR ok / new error at `[` (pre-existing).
- A variable named `until` in a REPEAT (`until++`, `UNTIL until(1) > 3`) (pre-existing).

**Further Compiler-mode C1 splits recorded in the ledger** (ANTLR ok / new error unless stated; no corpus file):

- `ORDERBY (INT) descending ASCENDING` and `SELECT (INT) select + 1`: the query clause position is not modelled (Task 6).
- `Foo{}{ a := { =>⏎RETURN 1⏎}, 2 }` stays an object initializer: `AreAllNamedMembersAt` returns at the first EOS inside a nested
  block lambda (Task 6 deferred minor; not a regression).
- `x := (a) TO (b)` outside a FOR: the cast operand look-ahead is one token deep and TO is never an operand (Task 4; ANTLR reads a
  cast).
- The WITH scan (Compiler mode): a soft-keyword opener that ANTLR reads differently (`switch(x)` read as SWITCH) can shift its depth
  by one (T6 fix round 1).
- Not in W5 and in no corpus file (T5 probes): the prefix range `a[..2]` / `x := ..5` (the `oracle_gap` fixture keeps `? a[..2]`)
  and `o:(cName)` (`#accessMemberWith`).

**Readings that follow ANTLR on purpose:**

- **Ruling T4-1**: `FOR i := 1 TO (nLen) STEP -1` is read as ANTLR reads it (LL and SLL): `TO ((nLen) STEP) - 1` with no STEP;
  `TO (n) STEP (k)` is `Cast(n, STEP(k))`; `(INT):x` is a cast. Blocks and locals are not affected. **Upstream observation (final
  review):** ANTLR reads `FOR … TO (nLen) STEP -1` as the cast `((nLen) STEP) - 1`, dropping STEP — worth an X# issue.
- **Ruling T5-2**: inside a query a clause keyword is never a cast operand (`IN (l) WHERE (c)`, `ORDERBY (x) DESCENDING`: ANTLR casts),
  and AWAIT before `-`, `+`, `^`, `:` is a name (ANTLR: AWAIT with a prefix operand). Both verdicts ok/ok; tree shapes differ.
- Ruling T2-3: the merged `][` token flattens trivia between the brackets; the oracle's first-error ordinal behind it is one lower
  than ANTLR's (reported only).
- Ruling T4-2: `LOCAL {a, b, c} := f()` stays an error (ANTLR rejects it without R913's `#xtranslate`); `LOCAL IMPLIED (a, b)` and
  `STATIC VAR (a, b)` stay errors.
- Ruling F-3: the LOCAL designation takes a single expression, the VAR designation a comma list (ANTLR accepts `VAR (a, b) := G(), H()`).
- `EXPORT LOCAL DLLEXPORT "x"` on one line is an error, as for ANTLR (the lexer makes DLLEXPORT a name behind LOCAL; T10).
- Ruling T6-2: `Foo{}{ a := 1, 2 }` is a collection initializer (ANTLR accepts it), against the plan's "reported".

**D2 (a+) gaps** (T7 concern 4, Rulings F-4 and T7 deferred minor):

- Only the first match word is checked: a line whose first word matches a rule but whose rest does not is still an opaque UDC node in
  the IDE (the exact form is D2 (b)); a lone `END garbage` is accepted (END is a command word); header words include rules of a
  header's excluded `#ifdef` branches; a text block also ends in front of a member boundary (the compiler reads to ENDTEXT).
- A one-line syntax error whose first identifier equals or abbreviates a standard-header `#command` word lost its Ide-mode diagnostic
  (`count := count +`, Task 7 minor). The fix wave's guard (Minor 6) keeps the diagnostic when the token behind the word continues a
  name (`:=` and the other assignment operators, `:`, `[`, `->`, `.` before a name, the binary operators that cannot start an
  expression or a file name). **Ruling F-4**: the guard is narrower than the finding, because the full list lost real command lines
  (R704 `USE .\Test\Test.dbf`, R758 `SELECT * FROM …`); **`total + (1` stays an opaque command line in Ide mode** without a diagnostic.
- The FoxPro forms `= expr` and `\text` (grammar statements without a dialect predicate) get the Ide-mode "unknown command" (no
  in-scope corpus line; T7 concern 5).

**Other deviations and limits:**

- Not reproduced on purpose (R18): Q68–Q82 (§9.1).
- Compiler mode makes every VO-style END-less property an error, as ANTLR does; a zero-accessor property gets a missing GET accessor
  (T6 D-6). Ide mode is unchanged.
- In Ide mode `a(), b()` on a non-command line is a comma list now (was one expression plus skipped tokens; no corpus diff; T10).
- Ruling T9-1: the nested-type scan's local-function count is not reset at a member boundary (documented; recovery-only shape).
- A nameless VOSTRUCT/UNION is skipped (pinned as 3 expected-unsupported entries, T9).
- Foreign-dialect and invalid-code files keep their frozen lines (D3): foreign `cascade` 28 and `unattributed` 42 (Ruling T8-2).
- **Evidence paths**: the W5 bench JSONs are scrubbed (`<user>`); the `bench-before.json` files of W1–W4 still embed the user name
  (8 occurrences each; W0's and every `bench-after.json` none).

## 12. Concerns

1. **net48 concat-vo per-document p95 without diagnostics** (§10.2): 3.22 ms median after vs W4's 2.82, above the paired before runs,
   but the same code swings by up to 1.7 ms between runs; far below 10 ms. Recorded for the D4 perf step, not analysed.
2. **Parked C1 items** (§11): the `default(T[])` / `NULL(T[])` regression of the fix wave was real (no corpus line, so the gate
   did not show it); fixed in the follow-up commit after this report (§11).
3. **Watcher coverage** (§10.3): three short-lived `XsParserBaseline` children were not fully pinned; the long runs were.
4. **Q80's mechanism** depends on the standard header's word set read through an Ide-mode parse (`IsStandardHeaderTranslateWord`);
   the five DBOrderSpec lines are its only corpus lines.
5. **Quirks without corpus lines** (Q70, Q72, Q76, Q77, Q78) rest on fixtures and unit tests only; Q72 has no fixture.
6. **Process**: three implementers used `sed -i` once on a tracked file (Tasks 1, 3, 9; each repaired and verified), one Python byte
   replace (Task 8); `MeasurementsTests.Measurements_ProduceAllFields` flaked with a negative memory delta under load in Tasks 5, 7 and
   8 (it passed in the pinned final run). `when-entries-confirmed.txt` is CRLF (Python on Windows), the two tsv files are LF.
7. **Harness known exceptions** 37, unchanged; none `gone`.

## 13. Rulings

Every ledger line that states a ruling (`.superpowers/sdd/2026-10-19-parser-phase1-sp2-w5/progress.md`), verbatim and in ledger order
(39 lines: P1–P4, T2-1 … T10-3, F-0 … F-6, the two `Final: parked` rulings); each states its cost if wrong. A status note follows where a
later task or this report settled it. The ledger lines that only refer to a ruling are listed at the end.

**Pre-flight**

- **P1** — Ruling P1: in Task 1, "a scope entry that matches no corpus file" is checked against the full corpus file list (`CorpusFiles.Files()`), not against the run's files; a `--files` or fixture run only reports scope entries unused in the run, and the stale-invalid-code failure applies only to invalid-code files that are in the run and compared — a partial run must not fail on files it did not see (same rule as the baseline's "a --files run never reports entries of other files as fixed") — cost if wrong: a stale scope entry is only caught by full runs (every wave-end run is one). *Status: implemented in Task 1 fix round 1.*
- **P2** — Ruling P2: implementers leave their changes uncommitted; the controller checks CRLF/BOM of changed code files, stages explicit paths and commits each task with the plan's message plus the attribution line; fix rounds likewise (W4 Ruling P4, plan Global Constraints over the template) — cost if wrong: none (same commits, different hand).
- **P3** — Ruling P3: the git bundle backup (Task 11 Step 6) runs in the controller after the final whole-branch review and its fix wave, so the bundle has the final state (W4 Ruling P3) — cost if wrong: none (a later bundle). *Status: open (after this report).*
- **P4** — Ruling P4: Task 11 is dispatched in two parts like W4 Task 9 (11a: gate run + performance + suite, evidence files; 11b: the report), committed together under the plan's Step 5 message — one context cannot hold the measurements and the closing report — cost if wrong: one more dispatch. *Status: 11a re-run on `146856c230` (Ruling F-2); this report is 11b.*

**Task 2**

- **T2-1** — Ruling T2-1: accept the VO `List<INT>[]` support that makes ArrayRankSpecifier.CloseBracketToken optional (VO lexes `[]` behind `>` as one bracketed string; needed for the brief's own `List<INT>[]{2}` in VO) — the node change goes into the W5 report's changed-shapes list — cost if wrong: one optional slot to revert. *Status: §9.2.*
- **T2-2** — Ruling T2-2: `MEMBER a[2][3]` without DIM keeps its diagnostic; the test uses `MEMBER DIM a[2][3]` (XsOracle: ANTLR rejects brackets without DIM) — grammar authority over the brief's sample — cost if wrong: one test sample.
- **T2-3** — Ruling T2-3: the `][` separator stays one merged RBRKT token (no node change); the one-lower oracle first-error ordinal after it is reported only — cost if wrong: a classifier split later (Phase 1). *Status: §11.*
- **T2-4** — Ruling T2-4: the when-entries harness is not required on partial `--files` smoke runs inside grammar tasks (it needs the full corpus; `--allow-gone` exists only for that case); Task 8 Step 4 and Task 10 run it on full runs — cost if wrong: a `when`-entry break found in Task 8/10 instead of here. *Status: the harness exited 0 on every full run (Tasks 3–10, gate).*

**Task 3**

- **T3-1** — Ruling T3-1: until Task 10 accepts them, smoke runs of later tasks exit 1 on the new M lines earlier tasks listed in their reports; implementers judge their smoke by the new/changed lines beyond those listed (no rolling scratch baseline) — the plan defers all acceptance to Task 10 — cost if wrong: an implementer misreads an earlier task's line as its own. *Status: Task 10 accepted 240 files.*
- **T3-2** — Ruling T3-2: MemberAccessExpressionSyntax.Name, ImplicitMemberAccessExpressionSyntax.Name (and the new MemberBindingExpressionSyntax.Name) typed ExpressionSyntax is accepted as a changed shape for the W5 report — needed for GenericName and AMP late names — cost if wrong: consumers lose the static name type. *Status: §9.2.*

**Task 4**

- **T4-1** — Ruling T4-1: accept the ANTLR-probe readings of ruling R-b including `TO (nLen) STEP -1` as a cast (ANTLR LL and SLL both read it so) and `(INT):x` as a cast; Task 9's `(INT):x` shape pin must expect a cast — cost if wrong: IDE tree shape of `FOR … TO (x) STEP` lines differs from intuition (blocks/locals unaffected). *Status: pinned in Task 9; §11 with the upstream observation.*
- **T4-2** — Ruling T4-2: tuple-expression elements as AnonymousMemberSyntax (names optional, `Tuple{1,"a"}`) instead of the brief's MemberInitializerSyntax; `LOCAL {a,b,c} := f()` stays an error (ANTLR rejects it without R913's #xtranslate) — grammar authority over the brief — cost if wrong: one element node kind.

**Task 5**

- **T5-1** — Ruling T5-1: the fix in the forked generator (src/Compiler/src/Tools/XsSyntaxGenerator/SourceWriter.cs + FORK-NOTES.md) for nodes without fields (OmittedExpressionSyntax) is in scope — the Global Constraints forbid hand-editing the generated file, not the generator — cost if wrong: one generator change to review.
- **T5-2** — Ruling T5-2: inside a query, clause keywords never become a cast operand, and AWAIT before `-`, `+`, `^`, `:` is a name: tree shapes differ from ANTLR (verdicts ok/ok); kept, listed in the W5 report's deviations — cost if wrong: IDE tree shape of rare forms. *Status: §11.*
- **T5-3** — Ruling T5-3: shape changes LambdaExpressionSyntax.Body → Expressions, CodeblockExpressionSyntax.Parameters → list of LambdaParameterSyntax (+ Modifier?, ConstKeyword?) accepted for the W5 report's changed-shapes list — cost if wrong: consumer updates. *Status: §9.2.*
- **T5-4** — Ruling T5-4: the review's Minor 1 (soft-keyword cast operand directly before a query clause keyword / ON / EQUALS / BY, and the FOR … TO analog `FOR VAR i := (INT) record TO 10`: ANTLR ok / new error), Minor 2 (`_queryDepth` not reset in ParseTupleExpression / ParseObjectInitializer / ParseCollectionInitializer / ParseAnonymousType), Minor 3 (OmittedExpressionSyntax reports IsMissing) and the ⚠️ `FROM c IN l SELECT (INT) group` (ANTLR ok / new error) are C1 splits on valid code; they are carried into Task 6 (the Compiler-mode C1 split task) instead of waiting for the final review — Task 6's purpose — cost if wrong: Task 6 grows by three small items. *Status: done in Task 6 (items a–d); q08/q09 remain (§11).*

**Task 6**

- **T6-1** — Ruling T6-1: R737's U rows come from `END CLASS<TAB>1` (a stray token the standard header's `#xcommand END <kw> <*any*>` removes), not from the IS clause — they move to Task 7 (command words) — cost if wrong: R737 stays U until Task 10 notices. *Status: closed by Task 7 (`CommandTextTrivia`); R737's lines are Q50, Q15 and frozen `A` (§6).*
- **T6-2** — Ruling T6-2: `Foo{}{ a := 1, 2 }` is accepted (ANTLR accepts it), against the brief's "reported" — grammar authority over the plan's Ruling F-2 wording — cost if wrong: one Compiler-mode diagnostic.
- **T6-3** — Ruling T6-3: ruling R-c is implemented as "memvar option at the block start AND at the statement" because ANTLR's verdict on probe d03 needs both — cost if wrong: a rare pragma placement verdict.
- **T6-4** — Ruling T6-4: the initializer-kind change and the T5-4 cast changes apply in Ide mode too (accepted explicitly; the brief's "Ide mode keeps today's trees" targets the C1-split diagnostics, and both changes are grammar readings, not diagnostics; no golden or corpus line changed) — cost if wrong: IDE tree shapes of those forms.

**Task 7**

- **T7-1** — Ruling T7-1: TEXT…ENDTEXT — XsParser shows a closed PP_text block; that is XsParser's correct view, not Q66 (an unclosed command block), so under R18 the adapter emits the block (BlockBuilder) and the Q66 attribution of it is removed; sent to the implementer before the task review — cost if wrong: one block kind in the adapter. *Status: done (`AddTextBlock`); Q74 for the continuation case.*
- **T7-2** — Ruling T7-2: the 5.364 ms is recorded, not acted on in Task 7; Task 11 measures with the process opted out of EcoQoS and interleaved before/after runs, then applies D4's stop rule — cost if wrong: a perf regression found in Task 11 instead of here. *Status: done in Task 11a (§10): 2.215 ms, stop rule not triggered.*

**Task 8**

- **T8-0** — Ruling T8-0: Task 8 also writes the cause rules for the W5 quirks that still produce unattributed in-scope lines — Q68 (R925 `GLOBAL::` statement block, 2 lines) and Q69 (C893 tuple types/designations, 20 lines) — and checks Q70–Q74 for corpus lines without a cause; Task 8 is the wave's cause-rule task and Task 10 must find no unattributed in-scope line from a named quirk — cost if wrong: Task 8 grows by two rules. *Status: done; the check found Q71's 14 lines.*
- **T8-1** — Ruling T8-1: the internal `XsIdeAdapter.PreprocessedText` (XSharpSyntax.Ide) added for the `oldStopInExcludedCode` fact is accepted outside the Diff-only file list — the preprocessor's syntax types are internal to XSharp.CodeAnalysis and the Ide assembly already has access; no behaviour change — cost if wrong: one internal helper to move.
- **T8-2** — Ruling T8-2: Step 4's "cascade only C461 left" is read for in-scope files under D3 (C461 is invalid-code; in-scope cascade 0); the 28 foreign-dialect cascade lines stay frozen for the dialect sub-project — cost if wrong: none for the gate.

**Task 9**

- **T9-1** — Ruling T9-1: the nested-type scan's local-function count reset stays documented only (a reset needs its own TypeScanEvents event; recovery-only shape) — cost if wrong: a scan/parse disagreement after a stray END FUNCTION behind an END-less local function.
- **T9-2** — Ruling T9-2: the XsTokenAdapter `sources` allocation goes to the D4 perf step; `WITH (o)` is covered by Task 6's WITH work (Compiler mode) — cost if wrong: one Ide-mode WITH (o) shape left for the final review. *Status: §16 (perf step).*

**Task 10**

- **T10-1** — Ruling T10-1: C373 — FunctionDeclarationSyntax and MethodDeclarationSyntax get the optional `vodummyclauses` tokens of XSharp.g4 103-105 (ExportKeyword?, LocalKeyword?, DllExportKeyword?, DllExportName? — STRING_CONST), parsed in both modes in front of the EOS; the IDE adapter keeps XsParser's view (no entity change) — not a stop-rule case: W5 is the last wave and no later wave depends on these node shapes; shape change listed in the W5 report — cost if wrong: four optional slots. *Status: §9.2; C373 V fixed.*
- **T10-2** — Ruling T10-2: R902 — ExpressionStatementSyntax follows XSharp.g4 699 `Exprs+=expression (COMMA Exprs+=expression)*`: its single Expression becomes a separated list `Expressions` (every consumer updated; one-element lists for every existing statement), in both modes — the grammar's own shape over a second node kind; shape change listed in the W5 report — cost if wrong: a consumer-wide rename. *Status: §9.2; R902 V fixed.*
- **T10-3** — Ruling T10-3: R930 (file-wide `NAMESPACE x`, Q26 file-wide form) is accepted on the implementer's probe t10r/p3 (oracle ok/ok; the new side's namespace view follows the grammar) — cost if wrong: one Q26 line attributed to a quirk instead of an adapter fix.

**Final review**

- **F-0** — Ruling F-0: the final whole-branch review starts now over f19cfb7807..79b260a2dc, in parallel with Task 11a's detached bench runs — Task 11 adds only docs/evidence, and a fix wave would require re-running the gate and the bench anyway, so knowing early saves the wait — cost if wrong: a re-run of Task 11a's measurements after the fix wave.
- **F-1** — Ruling F-1: one fix wave covers Important 1 and 2 (rows 3, 31, 52 included) and Minors 3, 4, 5, 6, 7; Minor 8 goes to the D4 perf step; every other deferred minor "can wait" per the final review's triage and is listed in the W5 report's hand-over — the reviewer's recommendation plus the cheap C1 items 6 and 7 — cost if wrong: one fix wave slightly larger than recommended. *Status: done in `146856c230` (§14, §16).*
- **F-2** — Ruling F-2: the running Task 11a bench (before1 done, after1 in progress) is stopped and discarded, and Task 11a (gate run + bench + suite) is re-run on the post-fix-wave HEAD, so the W5 report's measurements describe the final code (Ruling F-0's planned cost) — cost if wrong: ~2.5 h of bench time. *Status: done (T11a).*
- **F-3** — Ruling F-3: Minor 4 — only the LOCAL designation is single-expression; the VAR form keeps its comma list because ANTLR accepts `VAR (a, b) := G(), H()` (probe) — cost if wrong: one C1 shape.
- **F-4** — Ruling F-4: Minor 6 — the continuation guard is narrower than the finding: `.` counts only before a name, and `+ - ^ ++ -- * / % & (` do not count, because the full list lost real command lines (R704 `USE .\Test\Test.dbf`, R758 `SELECT * FROM …`); `total + (1` stays an opaque command line in Ide mode — name it in the W5 report — cost if wrong: some Ide-mode syntax errors on command-word lines stay silent. *Status: §11.*
- **F-5** — Ruling F-5: Minor 7 — `[]` inside typeof(…)/sizeof(…) is an array rank (valid code; the first fix produced 5 V lines); __CastClass is not exempt (ANTLR rejects it) — cost if wrong: none for valid code. *Status: the parked `default(T[])` / `NULL(T[])` item follows from its scope (§11).*
- **F-6** — Ruling F-6: Task 11a's uncommitted evidence (gate run of 79b260a2dc) is superseded; Task 11a is re-run on 146856c230 and overwrites it (Ruling F-2). *Status: done.*
- **Parked 1** — Final: parked — `default(T[])` / `NULL(T[])` now give ANTLR ok / new error (the typeof/sizeof type-operand exemption of Ruling F-5 does not cover DEFAULT and the NULL literal invocation; XSharp.g4 933/949 take a datatype) — Ruling: real and deferred (the process allows one fix wave; no corpus line, gate unaffected); one-line fix listed first in the W5 report's hand-over — cost if wrong: a C1 split on valid `default(T[])` code until fixed. *Status: §16, first item.*
- **Parked 2** — Final: parked (out of scope, pre-existing) — `typeof(List<INT>[])` ANTLR ok / new error at `[`; a variable named `until` (`until++`, `UNTIL until(1) > 3`) in a REPEAT — Ruling: hand-over items for the W5 report — cost if wrong: two more known C1 splits. *Status: §16.*

The final review's upstream observation (ledger, no ruling): "ANTLR reads `FOR … TO (nLen) STEP -1` as the cast `((nLen) STEP) - 1`,
dropping STEP — worth an X# issue; noted for the W5 report" (§11).

**Ledger lines that only refer to a ruling** (verbatim):

- `| T1 ↔ DiffRunTests `--files` runs | T1 "a scope entry that matches no corpus file fails every run" vs. partial runs (`--files`, fixture corpora) | conflict for partial runs → Ruling P1 |`
- `| T2 → T3 → T4 → T5 → T6 → T7 | share `XsLanguageParser.Expressions.cs`, `Statements.cs`, `Syntax.xml`, `XsSyntaxKind.cs`, goldens, fixture indexes | sequential per plan; kinds assigned sequentially per range (W4 Ruling P1 pattern) |`
- `| Plan Global Constraints ↔ implementer template | plan: "Implementers do not run git add/git commit; the controller commits"; template: implementer commits | conflict → Ruling P2 |`
- `| T11 self | gate run, perf vs f19cfb7807, report, backup after final review | backup timing → Ruling P3 |`
- Task 1: review 1 — spec ❌ (1 Important: fixture/explicit-list runs fail on scope entries outside their list, against Ruling P1); quality Needs fixes
- Task 6: controller corpus check t6-r3-ctl (pinned): diffs identical to t6-fix-full (in-scope U 68, V 3, new M 68 = earlier tasks' + C677's, changed 4, V new 0); exit 1 only from unaccepted lines (Ruling T3-1)
- Task 7: Ruling T7-1 applied, committed (AddTextBlock; Q74 = XsParser misses an ENDTEXT after a line continuation; next free Q75); review dispatched over b4fa5609b1..HEAD
- Task 11a: dispatched (BASE 79b260a2dc) — gate run on clean HEAD, performance vs f19cfb7807, pinned suite, evidence (Ruling P4)
- Task 11a (re-run): dispatched on 146856c230 (Ruling F-2)

## 14. Deferred minors (triaged by the final review)

The `minor (deferred)` and `parked` lines of the ledger, verbatim, by task, each with its triage: *fixed* in the final fix wave,
*can wait* or *parked*. The final review's triage table is recorded in the review itself, not in a workspace file; its outcome is
the ledger's Ruling F-1 line (rows 3, 31, 52 with Important 1 and 2, Minors 3–7 fixed; Minor 8 to the D4 perf step; every other
deferred minor "can wait") and `final-fix-findings.md`. Row numbers count the deferred lines in ledger order. Where a "can wait" item
was closed by later work of the wave, the note says by what.

**Task 1**

- (1) self-check run skips the scope bookkeeping failures (documented in README). *(Can wait.)*
- (2) ReportWriter.GateSection recounts U/M per class instead of rendering from GateView (two counting paths). *(Can wait.)*
- (3) GateView.Compute `oracleRan` parameter redundant. *(Fixed: Important 1, `Pass` requires `OracleRan`.)*
- (4) an explicitly given but missing --scope file silently gives an empty scope (baseline would be a setup error). *(Fixed: Important 1, exit 2.)*
- (5) ProjectDialectFor reads only plain `<Compile Include>` and the first `<Dialect>` (no conditions/Update); no effect on today's foreign projects. *(Can wait.)*
- (6) implementer used sed -i once on DiffRunTests.cs (repaired, CRLF+BOM verified) — process only. *(Can wait; process.)*
- (7) new test ScopeEntry_CommittedScopeInAFixtureRun_IsOnlyReported asserts on the text "FoxProClassMembers" of a committed scope.json reason. *(Can wait.)*
- (8) every explicit-list run enumerates the whole corpus via CorpusFiles.Files() (small cost). *(Can wait.)*

**Task 2**

- (9) merged `][` token flattens trivia between the brackets (comments, `;` continuation) — add round-trip/recovery samples. *(Can wait.)*
- (10) Stress.cs s_specials not extended for `<INT>{`, `STACKALLOC `, `][`, `ARRAY OF INT {5}` (Task 10 Step 1 adds W5 specials — include these). *(Can wait; closed by Task 10 Step 1, all four specials present.)*
- (11) `(INT PTR) <INT>{…}` / `(OBJECT[]) <INT>{…}` read as casts; ANTLR's quick check casts only `(KEYWORD)` with La(3)==RPAREN. *(Can wait; closed in the wave: `(INT PTR) <INT>{…}` is an error since Task 4, `(OBJECT[]) <INT>{1}` since the fix wave's Minor 7, both as for ANTLR.)*
- (12) no RED evidence for BracketedStringRank_Vo; RED/GREEN filter sets differ. *(Can wait.)*
- (13) VO fixture vo_arrays_typed.prg lacks STACKALLOC, ARRAY OF INT {5} {…}, <List<INT>>{…}, THROW. *(Can wait.)*

**Task 3**

- (14) implementer used sed -i on Expressions.cs (repaired, verified) — process only, second occurrence (Task 1 too). *(Can wait; process.)*
- (15) Q68 fixture-allowlist entry 383 covers all Blocks MissingInNew of member_access.prg (narrow or split the fixture). *(Can wait.)*
- (16) ALIAS right side with a prefix operator: `(c)-> ++n + 1` → `((c)->++n) + 1`, ANTLR reads `(c)->(++n + 1)`; `!a == b` inconsistent; tree shape only — document or align. *(Can wait.)*
- (17) `f(o:a < b, c > (d))` reads as a generic call (C# follower rule, as W1 for names). *(Can wait.)*
- (18) ParseSimpleNameInExpression vs ParseSimpleMemberName near-identical; cross-reference doc comments. *(Can wait.)*

**Task 4**

- (19) p3 probe output not saved (reviewer re-ran it, readings match). *(Can wait.)*
- (20) IsTupleTypeStart treats any `(` in ParseType as a tuple type → worse diagnostics for `x := (a) ASTYPE (b)` (ANTLR rejects too). *(Can wait.)*
- (21) cast operand look-ahead is one token deep; known divergences `x := (a) TO (b)` outside FOR (no corpus file) and LINQ `WHERE (c) SELECT (a)` (Task 5 needs a query-clause context). *(Can wait; the LINQ part closed by Tasks 5–6, `x := (a) TO (b)` open, §11.)*

**Task 5**

- (22) inconsistent restore style of `_queryDepth` (try/finally vs inline). *(Can wait.)*
- (23) report counts off (39 truncation samples, oracle_gap golden span change). *(Can wait.)*
- (24) MeasurementsTests.Measurements_ProduceAllFields flaked once with a negative memory delta under load (pre-existing test). *(Can wait.)*
- (25) generated OmittedExpression green factory allocates per call (cached singleton cleaner). *(Can wait.)*

**Task 6**

- (26) AreAllNamedMembersAt returns at the first EOS inside a nested `{` (block lambda) → `Foo{}{ a := { =>⏎RETURN 1⏎}, 2 }` still an object initializer (ANTLR ok / new error; not a regression). *(Can wait; §11.)*
- (27) parameter Span not cut at the block-lambda line (DefaultValue is) — possible future Q72 M line; mention in the Q72 note. *(Can wait.)*
- (28) `_withDepth` / `_forHeaderDepth` restore without try/finally while ParseStatementBlock uses try/finally — consistency. *(Can wait.)*
- (29) ParseBodyBlock restores _bodyBlockBase/_bodyBlockKind without try/finally (parser never throws). *(Can wait.)*
- (30) oracle probes compare verdicts only; new-parser tree shapes of the WITH forms not compared with ANTLR's. *(Can wait.)*

**Task 7**

- (31) a failing conditionals-only preprocessor (e.g. include locked during save) sets the word set to Empty → every SET/USE line gets XS9002; return null (unchecked) instead. *(Fixed: Minor 5.)*
- (32) ConditionalWeakTable.Add race returns the caller's own (equal) set instead of the stored one. *(Can wait.)*
- (33) Substring(0, 4) allocation per abbreviated lookup on suspect lines (error/UDC path only). *(Can wait.)*
- (34) "Command lines" report table marks rule-less opaque grammar lines (`DO name WITH`, Ide `CLASS{`, bare UNTIL) as "Rule word: yes". *(Can wait.)*
- (35) ENDTEXT detection duplicated in Statements.cs and BlockBuilder.cs. *(Can wait.)*
- (36) udc_lines fixture-allowlist entry (Blocks MissingInNew) unrestricted. *(Can wait.)*
- (37) D2 a+ gap widened by abbreviation — a one-line syntax error whose first identifier abbreviates a std-header #command word (`count := count +`) loses its diagnostic in Ide mode; name it in the W5 report. *(Fixed: Minor 6, narrowed by Ruling F-4; `total + (1` remains, §11.)*
- (38) CauseAttributor.cs:555 `OneWordEndLine =new Regex(` spacing; no test for a newly typed #command/#include line (full reparse expected via DirectiveLinesChanged). *(Can wait.)*

**Task 8**

- (39) q3_eof / q4_line re-implement the fact's definition; add new-side checks (New < Old; new stop before END line) or document "predicate is the formula". *(Can wait.)*
- (40) GlobalScopeQuirk gives Q75 when the preprocessor fails (empty lists); guard with an explicit failed result. *(Can wait.)*
- (41) Q71 OutWord matches OUT inside a string literal/comment on a LOCAL/VAR line. *(Can wait.)*
- (42) IsTupleTypeQuirk FindIndex stops at the first tuple parameter. *(Can wait.)*
- (43) OldFacts.cs:68 JsonNames line ~170 chars. *(Can wait.)*
- (44) no RED for the three facts' tests; one Python byte replace in AllowlistTests.cs (file intact); MeasurementsTests flake again (memoryPerKLineKB negative) — track. *(Can wait.)*
- (45) allowlist.json entries 100–102 reason text not re-checked against the stricter definition. *(Can wait.)*

**Task 9**

- (46) implementer used sed -i on expected-unsupported.json (eol=lf by attribute, diff 24 insertions only). *(Can wait; process.)*
- (47) unrelated one-space comment alignment change at `case XsSyntaxKind.NOP:` (Statements.cs). *(Can wait.)*
- (48) AttributeLists_BalancedGroups fuzz never reaches the ParseAttributeLists overshoot fallback (branch stays uncovered, documented). *(Can wait.)*
- (49) LocalFunction_AfterContinuation remark about XsParser's view unverified (no golden possible). *(Can wait.)*
- (50) PrivateWithAs hard-codes offsets 14/29 (use IndexOf). *(Can wait.)*
- (51) sed -i once on expected-unsupported.json (process; third implementer). *(Can wait; process.)*

**Task 10**

- (52) Q80 (IsReadAsStatement) checks the consequence, not the abbreviation mechanism. *(Fixed: Important 2.)*
- (53) Q4 namespace form (OldStopPastNamespaceEnd) accepts any new end before END NAMESPACE (require n's own END line). *(Can wait.)*
- (54) no RED run for OracleTests.VoDummyClausesAndExpressionLists_AgreeWithAntlr though it compiled before part 2. *(Can wait.)*
- (55) committed evidence files accepted-files.tsv / residue.tsv / when-entries-confirmed.txt are CRLF in HEAD (W4's are LF). *(Can wait; today the two tsv files are LF and the harness output CRLF, §12.)*
- (56) t10s-final ran on the uncommitted part-2 tree (header.commit 5fc424138f); Task 11's gate run must be on a clean HEAD. *(Can wait; closed: the gate run is on the clean HEAD `146856c230`.)*
- (57) IsFileWideNamespacePopped does not exclude another Namespace between the file-wide NAMESPACE and the entity. *(Can wait.)*
- (58) 7 CS8602 warnings in ParserLocalFunctionTests.cs (pre-existing, untouched). *(Can wait.)*

**Final review**

- (59) Final: parked — `default(T[])` / `NULL(T[])` now give ANTLR ok / new error (…; full text in §13). *(Parked; first hand-over item.)*
- (60) Final: parked (out of scope, pre-existing) — `typeof(List<INT>[])` ANTLR ok / new error at `[`; a variable named `until` (`until++`, `UNTIL until(1) > 3`) in a REPEAT (…; §13). *(Parked.)*
- Minor 8 of the review (not a ledger minor): the header word cache holds `SourceText` strongly. *(D4 perf step, Ruling F-1.)*

## 15. Test suite

`dotnet test Artifacts\bin\XSharpSyntax.Tests\Debug\net9.0\XSharp.Syntax.Tests.dll`, pinned to the P-cores
(`start "" /affinity FFFF /b /wait dotnet test …`), on the Debug build of Step 1, before the bench (T11a §3):

| State | Tests | Failed | Test time (VSTest) | Wall |
|---|---:|---:|---:|---:|
| W4 report (`50b7c8feec`) | 10,172 | 0 | 2 m 19 s | 148 s |
| W4 final (after its fix wave) = W5 baseline | 10,193 | 0 | 2 m 12 s (not pinned) | |
| superseded first Task 11a run (`79b260a2dc`) | 10,490 | 0 | 2 m 11 s | 134 s |
| **After W5** (`146856c230`) | **10,546** | **0** | **2 m 22 s** | 150.4 s |

Counts per task (each task's final full run): Task 1 10,227 (10,226 + fix round); Task 2 10,245; Task 3 10,256; Task 4 10,272;
Task 5 10,288; Task 6 10,363 (10,330, fix rounds 10,346 / 10,353 / 10,363); Task 7 10,380 (10,378 + Ruling T7-1); Task 8 10,400;
Task 9 10,457; Task 10 10,490 (part 1 10,469); final fix wave 10,546 (+56 cases). 10,193 → 10,546 is +353 tests (+3.5 %); the pinned
time is 3 s above W4's 2 m 19 s. Nothing skipped (`Goldens_AreFresh` and `Dump_IsDeterministic` ran); the known
`Measurements_ProduceAllFields` flake did not occur. Task 6 added about 70 oracle parses (`XsOracle.Check` per sample) to the
suite (T6 concern 4).

## 16. Hand-over (after SP2)

W5 is the last wave of SP2, so every open item goes to the work after it. The final review's Important findings and Minors 3–7 are
fixed and not in this list.

**First**

- ~~The parked `default(T[])` / `NULL(T[])` C1 split (a regression of the fix wave): extend the type-operand exemption of Ruling F-5 to
  DEFAULT and the NULL literal invocation (XSharp.g4 933/949); one line plus oracle probes.~~ Done in the follow-up commit (§11).

**Known C1 splits and readings (§11)**

- `typeof(List<INT>[])`; `until` as a variable in a REPEAT; `ORDERBY (INT) descending ASCENDING`, `SELECT (INT) select + 1` (query clause
  position); the nested block-lambda initializer kind; `x := (a) TO (b)` outside FOR; the WITH scan's soft-keyword openers; the prefix
  range `a[..2]` / `..5` and `o:(cName)`.
- Upstream: file an X# issue for ANTLR's `FOR … TO (nLen) STEP -1` reading (Ruling T4-1).

**Outside SP2, before a push or merge** (the plan's Task 11 Step 4 list)

- Rebase on `origin/dev`, with the `XSharp.g4` drift check since `1b0e183223` (the grammar the new parser follows; not checked in this
  report).
- Make `XSharp.Syntax` internal before any dev merge.
- Scrub the evidence paths: the `bench-before.json` files of W1–W4 still embed the user name (W5's are scrubbed).
- The **D4 perf step** (user decision D4 (a), stop rule not triggered): the net48 concat-vo per-document p95 without diagnostics
  (1.16 → 2.82 ms in W4, 3.22 ms median now, noisy), the with-diagnostics p95's sensitivity to GC placement on a 1,000-edit document, the
  `XsTokenAdapter` `sources` allocation (Ruling T9-2), the `IsAtAccessorBodyEnd` and `HasTypeClauseOnLine` scans, the header word cache
  holding `SourceText` strongly (final review Minor 8).
- The verified UDC marking of **D2 (b)** together with the Phase 1 classifier (opt-in marking in the XCA preprocessor; (a+)'s word set
  is its fallback); it closes the (a+) gaps of §11.
- The **foreign-dialect files** for the dialect sub-project: 167 files with U 149 / M 394 (`cascade` 28, `unattributed` 42) / V 1
  (C970), per file in `report.md`; the invalid-code entries C461, C469, C861, `tester.prg`.
- The git bundle backup after this report (Ruling P3).

**Can-wait minors** (§14): Task 1 (1, 2, 5, 7, 8), Task 2 (9, 12, 13), Task 3 (15–18), Task 4 (19, 20, and 21's `x := (a) TO (b)`),
Task 5 (22–25), Task 6 (26–30), Task 7 (32–36, 38), Task 8 (39–45), Task 9 (47–50), Task 10 (53, 54, 55, 57, 58); the process notes
(6, 14, 46, 51).

**Standing state**: 37 harness known exceptions (none `gone`); quirks without corpus lines Q70, Q72, Q76–Q78; next free quirk Q83,
allowlist entry 106, kinds declarations 1058 / statements 1145 / expressions 1245 / types 1313.

## 17. SP2 closing section

### 17.1 Headline numbers per wave

Each row is the wave's final run (the report's §1 table; W0's A-line count is the "Before W1" row of W1 §1); the suite is the
wave report's pinned count, with the count after the wave's final fix wave in brackets; Gate 0 is the net48 incremental p95 with
diagnostics (aggregate, limit 10 ms) and the net48 full parse vs lex + XsParser of the wave's after-bench.

| State | Unsupported | Allowlisted | Mismatch | A lines | V lines | Tests | Gate 0 incr. p95 (ms) | Full parse vs lex + XsParser (ms) |
|---|---:|---:|---:|---:|---:|---:|---:|---|
| Before W0 (R2 final) | 79,276 | 48,460 | 12,105 | – | – | 8,831 | 3.709 | 2,423 vs 10,616 |
| W0 (`#if`, oracle C1) | 78,940 | 48,519 | 10,831 | 3,086 | 1,460 | 8,936 | 6.483 | 5,542 vs 10,686 |
| W1 (types, type-level declarations) | 70,458 | 56,259 | 3,081 | 4,626 | 1,206 | 9,096 (9,108) | 4.359 | 3,165 vs 10,293 |
| W2 (attributes, signatures, properties, events) | 44,544 | 60,790 | 2,400 | 6,602 | 912 | 9,260 (9,265) | 4.934 | 3,208 vs 10,038 |
| W3 (VO entities, file-wide declarations) | 5,803 | 67,204 | 2,782 | 10,421 | 605 | 9,402 (9,415) | 3.327 | 3,247 vs 10,060 |
| W4 (statements) | 648 | 72,838 | 2,000 | 10,726 | 193 | 10,172 (10,193) | 2.090 | 3,320 vs 9,933 |
| **W5 (long tail, push gate)** | **169** (in scope 0) | **73,614** | **1,620** (in scope 1,206, all `xsparser:*`) | **11,455** | **1** (in scope 0) | **10,546** | **2.215** | **3,397 vs 10,275** |

The "Before W0" Gate 0 column is W0's before-bench (`9dc5703bc6`); the test count is R2 §11 as W0 §9 cites it. W0's 6.48 ms is the
light preprocessor mode after Task 4 had tripped the stop rule (94.1 ms with the full preprocessor). Over SP2: Unsupported −79,107,
Mismatch −10,485, oracle disagreements 1,460 → 1, every in-scope mismatch a named quirk.

### 17.2 Quirk catalogue Q20–Q82

Q1–Q19 are report 1 appendix B and report 2 §8. Full rows with source and evidence: W0 §4.1, W1 §8.1 and §13, W2 §8.1, W3 §8.1,
W4 §9.1, this report §9.1.

| Quirk | XsParser behaviour (one line) | Wave |
|---|---|---|
| Q20 | an entity followed by an excluded `#if` region ends at the EOS of its last excluded line (or the `#endif` line) | W0 |
| Q21 | a `///` doc comment before an `#ifdef … #else` region is lost for the entity in the active branch | W0 |
| Q22 | a generic argument list closes at the first `>` (`Dictionary<STRING, List<INT>>`) | W1 |
| Q23 | one type suffix only; the generic argument list counts as it (a rank after `List<INT>` is dropped) | W1 |
| Q24 | `GLOBAL::System.String` is the type `GLOBAL` | W1 |
| Q25 | `USING STATIC UNSAFE x` gets Static only | W1 |
| Q26 | a BEGIN NAMESPACE leaves the entity stack before END NAMESPACE (popped by a FUNCTION/PROCEDURE or an unmatched END line) | W1 |
| Q27 | only the first INTERFACE parent is read | W1 |
| Q28 | `NEW()` constraint not consumed; later WHERE clauses lost | W1 |
| Q29 | every type after a type without END line is nested under it | W1 |
| Q30 | a bare `END` does not close an enum | W1 |
| Q31 | no FIXED modifier: `EXPORT UNSAFE FIXED DIM buf[…]` becomes a field named FIXED | W1 |
| Q32 | a parameter whose name is a keyword (or behind a VO bracketed-string attribute) gets no name, USUAL, a cut SourceCode | W1 |
| Q33 | generic arguments written as raw token texts (`List<INT PTR>` → `List<INTPTR>`) | W1 (fix wave) |
| Q34 | CustomAttributes include the leading trivia of the first `[` | W2 |
| Q35 | type-parameter text is attributes + name (`[Foo]T`) | W2 |
| Q36 | an END-less VO class with a continued attribute line keeps its header range | W2 |
| Q37 | a type's last member followed by an attribute line above END CLASS ends at that line's `]` | W2 |
| Q38 | a generic explicit interface name is cut at `<` | W2 |
| Q39 | varargs `...`: a nameless parameter, the AS type lost | W2 |
| Q40 | member constraints keep a trailing blank per part | W2 |
| Q41 | partial class parts merged case-insensitively; later parts' members filed under the first spelling | W2 |
| Q42 | a lone END of a property/accessor is not taken as its END line | W2 |
| Q43 | GLOBAL CONST: `Const` only on the second and later declarators | W3 |
| Q44 | VODLL SourceCode ends after the DLL name and one `.name` | W3 |
| Q45 | a VOSTRUCT without ALIGN gets `interfaces [""]` | W3 |
| Q46 | a VOSTRUCT/UNION (W5: any type) behind an END-less one in a namespace gets no parent and no namespace | W3 |
| Q47 | `INIT`/`EXIT PROCEDURE`: the INIT/EXIT token in BlockTokens instead of PROCEDURE | W3 |
| Q48 | inside a type member a `STATIC name` line is a field (narrowed to STATIC in W4) | W3 |
| Q49 | the parameter loop knows no IS: `pt IS _winPOINT` is USUAL and ends the list | W3 |
| Q50 | an initializer stops at IS | W3 |
| Q51 | EndColumn is no column of the end line when the end token is a multi-line comment | W3 |
| Q52 | `CATCH TO x` declares a local named `TO` | W4 |
| Q53 | a CATCH local is lost in the locals pass (line-consuming paths before the TRY) | W4 |
| Q54 | ENDTRY / ENDSEQUENCE / ENDFOR accepted in every dialect | W4 |
| Q55 | no locals for BEGIN USING / BEGIN FIXED declarations | W4 |
| Q56 | a lone END does not close WITH; the enclosing IF loses its ENDIF | W4 |
| Q57 | no local for `IS NOT T VAR x` | W4 |
| Q58 | a line with OUT anywhere goes only through the inline-OUT scan; LOCAL/VAR/FOR lines are never scanned for IS designations | W4 |
| Q59 | a member also gets the locals of its local functions | W4 |
| Q60 | a member whose last entity is a local function keeps only its header range | W4 |
| Q61 | a block open around a local function loses its later children | W4 |
| Q62 | a local function's Namespace misses the namespaces around its type | W4 |
| Q63 | an `END FUNCTION`/`END PROCEDURE` closes only a local function of the same kind | W4 |
| Q64 | the AS type behind a block lambda's closing `}` is lost | W4 |
| Q65 | a parameter default runs past the closing `)`; IN/OUT/REF behind it swallowed (W5: the return type too) | W4 |
| Q66 | a UDC/SET command line opens a block that never closes; the enclosing block's keywords are lost | W4 |
| Q67 | a stray `END <member>` pops every entity on the stack | W4 |
| Q68 | a `GLOBAL::…` statement line opens an unclosed `Global` block | W5 |
| Q69 | no tuple types and no designations | W5 |
| Q70 | a local's initializer is cut at AS / `,` inside a LINQ query | W5 |
| Q71 | a statement line holding OUT is read only for inline OUT locals; its LOCAL/VAR local is lost | W5 |
| Q72 | a default with a multi-line block lambda ends the parameter list | W5 |
| Q73 | `COPY STRUCTURE TO x` is a STRUCTURE entity named TO | W5 |
| Q74 | an ENDTEXT behind a line continuation is not seen | W5 |
| Q75 | a file without entities gets a `(Global Scope)` entity | W5 |
| Q76 | `@@` in a local function's Namespace for a keyword member name | W5 |
| Q77 | the parent of a local last entity is climbed at most twice | W5 |
| Q78 | `_DLL` parsing never checks the `:` | W5 |
| Q79 | the result text of a `#command`/`#translate` directive is read as statements | W5 |
| Q80 | a member name that abbreviates a standard-header `#translate` word is a UDC keyword: the line is no entity | W5 |
| Q81 | texts from token texts: `_` digit separators and doubled quotes lost | W5 |
| Q82 | the end column on a line with `;` delimiters drops each `;` and its blanks | W5 |

Next free: **Q83**.

### 17.3 What remains before a push (outside SP2)

The push gate of spec §2.1 passes on `146856c230`. Before the branch is pushed or merged (§16): the rebase on `origin/dev` with the
`XSharp.g4` drift check since `1b0e183223`; `XSharp.Syntax` made internal before any dev merge; the evidence path scrub (the W1–W4
`bench-before.json` files embed the user name); the D4 perf step with its list (the concat-vo per-document rise without diagnostics,
GC placement, the `sources` allocation, the `IsAtAccessorBodyEnd` / `HasTypeClauseOnLine` scans, the header word cache holding
`SourceText` strongly); the verified UDC marking of D2 (b) together with the Phase 1 classifier; and the foreign-dialect files for the
dialect sub-project. (The parked `default(T[])` / `NULL(T[])` fix is done, follow-up commit after this report.)

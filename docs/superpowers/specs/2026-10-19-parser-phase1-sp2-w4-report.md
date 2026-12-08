# Phase 1 SP2 W4 Report: Statements

| | |
|---|---|
| **Status** | Wave report of W4 (spec §5 row W4, §4.4), plan Task 9 |
| **Date** | 2026-10-19 |
| **Spec** | `2026-10-14-parser-phase1-sp2-grammar-gaps-design.md` (§2 gates, §4.2 adapter and quirk catalogue, §4.4 wave procedure) |
| **Plan** | `docs/superpowers/plans/2026-10-18-parser-phase1-sp2-w4.md` (plan commit `47be80d364`, code base `b6f4780783`) |
| **Basis** | W3 report `2026-10-18-parser-phase1-sp2-w3-report.md` (cited as W3); W2, W1 reports; report 1 / report 2 (R1, R2) for the quirk catalogue |
| **Branch** | `feature/parser-phase1-diff`. Measured state: corpus evidence on `1f8c71d3fb` plus the Task 9a working tree (committed as `19d2fca8a8`; the 9a fix round `50b7c8feec` changes one cause rule and its confirming run is byte-identical, §2); performance and test suite on `50b7c8feec` (§10, §15) |
| **Corpus** | Core/VO, 2,358 files (unchanged since R1; `git diff b6f4780783 HEAD -- src/Runtime src/CompilerTests` is empty) |
| **Old side** | `Artifacts\Shared\Debug\XSharp.VSParser.dll` (2026-10-14 19:00:47) and `XSharp.CodeModel.dll` (19:00:50), as in W0–W3; not rebuilt |
| **Evidence** | `phase1-evidence/sp2-w4/`: `report.json.gz` and `report.md` of the final run (final-tn), `self-check.md`, `accepted-files.tsv` (every accepted file with its entries and reasons, §6), `when-entries-confirmed.txt` (output of the standing harness, §5.3), `oracle-first-diagnostic.txt` (§7), `bench-before.json` / `bench-after.json` (§9) |

Sources of the numbers: the corpus numbers (§1–§8) are those of the Task 9a run evidence above and of the Task 1–9a reports
(`.superpowers/sdd/2026-10-18-parser-phase1-sp2-w4/task-<n>-report.md`, cited as T1 … T9a); the cost (§10) and the suite time
(§15) were measured for this report.

## 1. Result

**Every Core/VO statement of the W4 construct list is a real node now: jump and output statements, TRY, BEGIN SEQUENCE,
REPEAT, SWITCH, the BEGIN … END blocks, WITH, the declaration forms inside FOR/FOREACH/USING/IF and argument lists, LOCAL
FUNCTION/PROCEDURE, memvar and FIELD statements (decision D1), object/collection initializers, anonymous types and block
lambdas. The corpus run with the oracle exits 0 against the updated baseline, with zero crashes. Unsupported drops from 5,803
to 648; Mismatch drops from 2,782 to 2,000 (1,219 fixed, 437 new, 3 changed, every new or changed line attributed to an XsParser
quirk or an `#ifdef` shape); the LOCAL FUNCTION `cascade` lines are gone (1,248 → 75), and no new line is `cascade` or
`unattributed`. The oracle's "ANTLR error, new ok" files fall from 20 to 0 (D1), "ANTLR ok, new error" from 585 to 193.**

| Run | Unsupported | Allowlisted | Mismatch | A lines | V lines | Crash | Exit |
|---|---:|---:|---:|---:|---:|---:|---:|
| Before W4 (W3 final, `b6f4780783` baseline) | 5,803 | 67,204 | 2,782 | 10,421 | 605 | 0 | 0 |
| **After W4** (final-tn, new baseline) | **648** | **72,838** | **2,000** | **10,726** | **193** | **0** | **0** |
| Change | −5,155 | +5,634 | −782 | +305 | −412 | 0 | |

- **Construct list** (§3): every W4 row is at 0 except `'IN' in ForStatement` 7 / 1 (FoxPro `FOR EACH` in a file the corpus
  parses as Core: not a W4 gap, ANTLR errors too), `entity: LOCAL` 10 / 1 (a FoxPro script with LOCAL at file level) and the
  `'EXAMPLE'` rows (14 / 4, UDC lines, moved to W5 by Ruling T7-2). D1 puts three new rows in place of the memvar rows (§3).
- **Accepted** (§6): 437 new and 3 changed `M` entries, 305 new `A` entries, 16 unsupported+ entries and 1 new `V` line in 150
  files, each file accepted alone with `--accept <file>` after review. **No new-parser or adapter error was found** in the
  review, so no file was held back and nothing was routed back to a task.
- **Runner** (§5): 14 cause rules for W4 quirks (Q14c, Q47, Q52–Q55, Q57, Q59, Q62, Q64–Q67 with `Set(` as a Q66 variant, and
  the Q4 local-function form), Q48 narrowed to its STATIC form (Task 6), allowlist entry 96 (Q47, Ruling T9-5), 17 harness known exceptions (Ruling
  T9-4; 37 in total) and the harness's `gone` rule (Task 8). The standing harness confirms every `when` entry (X 10,726, Y 10,689,
  known exceptions 37, not confirmed 0, no `gone`, exit 0).
- **New quirks** (§9.1): Q52–Q67 (Q52–Q64 named in Tasks 2–7, Q65–Q67 in Task 9a, Ruling T9-2; Q53 widened by Ruling T9-3; next
  free Q68).
- **Oracle** (§7): "ANTLR ok, new error" 585 → 193, "ANTLR error, new ok" 20 → 0. The W4 first-diagnostic rows are gone
  (XS1073 `VAR` 130 → 0, `'TO' expected` 17 → 0, unexpected `{` 17 → 0); `'identifier' expected` 329 → 116, about 96 of which
  are typed literal arrays (W3 Ruling T2-1, W5). 413 V lines fixed, 1 new (`Memo.prg`, a typed literal array behind THROW).
- **Cost** (§10): Gate 0 passes. net48 incremental p95 with diagnostics **2.09 ms** (limit 10; before W4 3.14), full parse
  net48 **3,320 ms** vs lex + XsParser 9,933 ms (before 3,313 / 10,715). The diagnostics walk got cheaper (net48
  diagnostics-only p95 0.39 → 0.15 ms), probably because the opaque statement lines no longer carry skipped tokens (not measured
  separately). The net9 VO 10k per-document p95 with diagnostics (reported only) is **0.53 ms**, next to W3's 4.72 ms; the W3 final
  code measured again gives 0.77 ms, so W3's rise (W3 Ruling T8-3) does not reproduce. The net48 concat-vo document without
  diagnostics rose 1.16 → 2.82 ms (recorded, not analysed).
- **Final review and fix wave** (range `47be80d364..1cf72a81df`): verdict "with fixes", no Critical; six Important findings —
  three Compiler-mode C1 splits (a SWITCH without sections, stray CATCH/FINALLY/RECOVER/UNTIL lines, `USING LOCAL x := 1`), the
  duplication across tasks, the Q64 cause rule without the old missing-type check and two missing new-side pins — and the deferred
  minors triaged "fix now", all closed in one fix wave (Ruling F-1, §13, §14; the rest go to W5); the shapes of Ruling F-2 and F-3
  go to W5 (§11, §16); Rulings F-4 to F-6 record the fix wave's own decisions.
- **Test suite** (§15): **10,172 tests green, 2 m 19 s pinned** (W3: 9,402 tests in 2 m 3 s; +757 over W3's final 9,415);
  10,193 after the final fix wave.
- **Stress** (§2): `XSharp.Syntax.Bench --stress 100000 --seed 11` with the W4 specials: **0 mismatches**.
- **Concerns** (§12): the Gate A residue (`if-contains` 177, `unattributed` 121, `cascade` 75, `if-region` 12; 32 of the cascade
  lines are Q67 consequences, Ruling T9-6); Q53's cause rule recognises the quirk by its effect in the dumps, 4 of its 22 lines
  without a reproduced trigger (Ruling T9-3); D1 makes the FoxPro test files' `PUBLIC aValues(3,3)` lines class variables that end
  the method bodies (three new unsupported rows, FoxPro out of SP2 scope); the net48 concat-vo per-document p95 without
  diagnostics rose 1.16 → 2.82 ms (not analysed, far below 10 ms), while the net9 VO 10k rise of W3 (W3 Ruling T8-3) did not
  reproduce.

## 2. Runs

Commands from the repository root, output in the session scratchpad. The corpus runs of Task 9a were not pinned (timing was not
part of 9a; T9a §2); the benchmark and suite runs of this report were pinned to the P-cores (`cmd /c "start "" /affinity FFFF
/b /wait <exe> <args>"` or `start "" /affinity FFFF /b /wait …` in a wrapper script; the exit code of a corpus run is the one in
`report.md`). Build: `msbuild src\XSharpSyntax.slnx -restore -p:Configuration=Debug -p:Platform=AnyCPU` (exit 0, no change in
`XSharpCodeAnalysis\Generated`) after the stress specials and again after the runner changes.

| Run | Command | Unsupported | Allowlisted | Mismatch | Baseline result | Exit | Wall |
|---|---|---:|---:|---:|---|---:|---:|
| stress | `XSharp.Syntax.Bench --stress 100000 --seed 11` (Debug, W4 specials, unpinned): `stress: 100000 edits (6029 chains), seed 11, mismatches 0` | | | | **0 mismatches** | 0 | 322 s |
| self | `--self-check` | 0 | 0 | 0 | 0 differences | 0 | 164 s |
| w4 | (default, oracle on, runner of `1f8c71d3fb`) | 648 | 72,836 | 2,002 | M new 439 (unattributed 360), changed 3, fixed 1,219; A new 305; U +16/−1,251; V new 1, fixed 413 | 1 | 278 s |
| w4c | (final cause rules, allowlist entry 96) | 648 | 72,838 | 2,000 | M new 437 (0 unattributed, 0 cascade), changed 3; A new 305; U +16; V new 1 | 1 | 259 s |
| w4-update | `--update-baseline` | 648 | 72,838 | 2,000 | fixed entries, lowered counts and fixed V lines taken over | 1 | 263 s |
| acc-1…150 | `--files <f> --update-baseline --accept <f>`, one run per reviewed file (§6) | | | | each: new 0, changed 0, unsupported +0, A new 0, V new 0 after the update | 0 (all 150) | 1.2–11.7 s |
| **final-tn (evidence)** | (default threads, 20) | 648 | 72,838 | 2,000 | all 0 (M, A, U, V new/changed/fixed 0) | **0** | 298 s¹ |
| final-t1 | `--threads 1` | 648 | 72,838 | 2,000 | all 0 | 0 | 324 s |
| w4fix (9a fix round) | (default, on the fix round's tree, committed baseline) | 648 | 72,838 | 2,000 | all 0; cause counts identical to final-tn (Q59 69) | 0 | 290 s |
| w4final (final fix wave) | (default, on the fix wave's tree, committed baseline) | 648 | 72,838 | 2,000 | all 0; `jq -c '.diffs, .oracle'` MD5 identical to final-tn (causes included); harness exit 0 | 0 | 287 s² |

¹ The final-tn wall time ran concurrently with the test suite, so it is not comparable with the other rows.
² Unpinned, concurrently with the fix wave's stress run (Debug, `--stress 100000 --seed 11`: 0 mismatches). The fix wave changes
broken-code shapes only (a SWITCH without sections, stray middle keywords, `USING LOCAL`, a codeblock head without its closing
pipe), none of which occurs in the corpus, so the baseline is unchanged.

An intermediate run w4b (the first version of the W4 cause rules) differed from w4 only in causes (T9a §2). The w4 → w4c
differences are only causes plus entry 96 taking the two R897 `blockTokens[0].type` diffs (Mismatch 2,002 → 2,000).

**Thread check** (plan Step 4): `jq -c '.diffs, .oracle' report.json` of final-tn and final-t1 are identical (MD5
`bc45d04364cb4470965957ecb5ab1a27` for both), and `diff -rq` of the two `new\` folders is empty. Both runs: crashes old 0,
new 0, comparer 0, oracle 0. The 9a fix round's confirming run w4fix has the same MD5 (causes included), so the evidence was not
regenerated. The when-entry harness exits 0 on final-tn and on w4fix (§5.3).

`baseline.tsv` after W4: 15,438 lines (header, 2,358 `F`, 2,000 `M` (W3 2,782), 10,726 `A` (10,421), 160 `U` lines summing to 648
(W3 1,399 lines, 5,803), 193 `V` (605)), UTF-8 without BOM, LF. `git diff --numstat` of the 9a commit: 763 added, 2,891 removed.

## 3. Construct list

The plan's list (fresh run on `b6f4780783`), diffs / files before and after (final-tn `unsupportedConstructs`):

| Construct | Task | Before | After | Result |
|---|---|---:|---:|---|
| THROW / EXIT / LOOP / BREAK / NOP / YIELD | 1 | 189/46, 68/28, 5/3, 8/4, 58/18, 5/1 | 0 | closed |
| QMARK | 1 | 206 / 55 | 0 | closed; C461 has one `unexpected '?' in QoutStatement` (`?bbb`, invalid crash-test code, W5) |
| TRY, CATCH | 2 | 791/208, 234/89 | 0 | closed |
| BEGIN SEQUENCE | 2 | 520 / 32 | 0 | closed |
| REPEAT | 2 | 24 / 20 | 0 | closed |
| SWITCH, CASE, BEGIN SWITCH, `'VAR' in DoCaseStatement` | 3 | 718/196, 65/9, 8/6, 13/6 | 0 | closed |
| BEGIN LOCK / USING / UNCHECKED / CHECKED / SCOPE | 3 | 147/33, 9/8, 17/7, 3/2, 1/1 | 0 | closed |
| WITH | 3 | 6 / 5 | 0 | closed |
| `'VAR' in IfStatement`, `'RESULT' in IfStatement`, `'NPICFUNC' in ExpressionStatement` | 4 | 1,109/206, 31/18, 8/1 | 0 | closed (also `'VAR' in DoWhile/Return/ExpressionStatement` 2/1/5 → 0) |
| `'AS' in ForStatement` | 4 | 320 / 23 | 0 | closed |
| `'IN' in ForStatement` | 4 | 7 / 1 | 7 / 1 | **not a W4 gap**: `XSharp.VFP.Tests/AMembersTests.prg` `FOR EACH VAR cMember IN aInfo`; EACH is a keyword only in the FoxPro lexer and the corpus parses the file as Core, as ANTLR does (oracle error/error). Same for `'IN' in ForeachStatement` 2/1 (R828 `FOREACH m.iterator IN`) and `'AFILES' in ForStatement` 5/1 (C833 `FOR EACH M.lcFile`), both error/error |
| USING | 4 | 28 / 9 | 0 | closed |
| `entity: END FUNCTION` / `END PROCEDURE` / `LOCAL` / `END CLASS`, `'FUNCTION' in LocalDeclarationStatement` | 5 | 43/5, 3/1, 25/3, 15/3, 16/9 | 0, 0, **10/1**, 0, 0 | closed; the `entity: LOCAL` 10/1 left is `XSharp.VFP.UI/FoxProClassMembers/dumpMembers.PRG` (a FoxPro script with LOCAL at file level, in the before count too; FoxPro is out of SP2's scope), not a LOCAL FUNCTION |
| PRIVATE, PUBLIC, FIELD | 6 | 6/2, 9/2, 33/6 | 0 | closed; D1 consequences in their place: `entity: END METHOD` 6/2 and `unexpected '(' in FieldDeclaration` 9/1 (CopyToTests/CursorToXmlTests `PUBLIC aValues(3,3)` class-variable lines end the method body), statements at entity level (OtherTests, TypeTests; part of `entity: statement or expression at entity level`) |
| `'{' in LocalDeclarationStatement`, `'EXAMPLE' in Local/ExpressionStatement` | 7 | 95/10, 14/4 | 0, **14/4** | `{` closed; `EXAMPLE` moved to W5 by Ruling T7-2 (`#xtranslate WITH` UDC lines, `new Example()`) |
| `'=>' in LocalDeclarationStatement` / `ReturnStatement` / `ExpressionStatement` | 7 | 56/2, 12/2, 1/1 | 0 | closed |
| `'{' in FieldDeclaration` (W3 "Not in W3" row) | – | 3 / 1 | 0 | gone |

**Not in W4** (the plan's list, before → after, final-tn): `SET` 99/10 → 100/10 and `command (name followed by
name/keyword/literal)` 74/25 → 77/24 (UDC lines, W5; more diffs fall into them now that the bodies parse);
`unexpected '?' in PropertyDeclaration / ReturnStatement / LocalDeclarationStatement` 85/16, 32/6, 18/3 → 85/16, 32/6, 18/3 (plus
`ExpressionStatement` 3/2), null-conditional `?:`; `':' in LocalDeclarationStatement` 33 → 33/5 (`GLOBAL::`, XPP `::`);
`'.' in LocalDeclarationStatement` 10 → 11/4 (FoxPro `m.var`); `'AS' in ExpressionStatement` 7 → 5/1 (VFP `CastTests.prg`; the
C799/R699 lines are gone); `'U' in LocalDeclarationStatement` 14 → 14/1; `'NINT'` 16/1, `'SET' in LocalDeclarationStatement`
8/1, `'ELEMENT'` 6/1 unchanged. Closed although not W4 rows: `'_' in IfStatement` 10 → 0 (`MemVar.prg` `OUT VAR _`, Task 4),
`'VAR' in ExpressionStatement` 5 → 0 (`ArrayTests.prg` `a[1] IS MyTestClass VAR tc1` in an argument, Task 4, not a typed literal
array as the plan assumed), the single-token rows `'KNOTIFICATION'`, `'KWHERE'`, `'NMODE'`, `'NFETCHTYPE'`, `'KFIELDINFOTYPE'`
→ 0 (statements behind `SWITCH (INT) kWhere`, Task 3; checked for `Split Window.prg`) and `'S'` 6/1 → 0 (R753). Tuple
deconstruction `{a, b} := f()` (`R913.prg`) is a `V` line (ok/error), not a `U` row. Also left (W5 or out of scope): `entity:
statement or expression at entity level` 26/12 (XPP `exported:`/`endclass` files, C431 `propcommand`, C861 `CLOSE`, R826
`REQUEST`, C904 memvar, the D1 VFP files), `entity: DEFINE CLASS` 9/7, the XPP class rows (`'CLASSFIELD'`, `'EXPORTEDFIELD'`,
`'INITCLASS'`, …), `entity: unexpected token COLON` 4/2.

Unsupported in total: 5,803 → 648 (69 constructs; W3 246).

## 4. Mismatches by cause

### 4.1 Before and after

Joined on the identity (path, area, rule, key, field, occurrence) against W3's `report.json` (`sp2-w3/report.json.gz`; T9a §4.1):

| Cause | Before W4 | After W4 | Fixed | New | Known re-attributed |
|---|---:|---:|---:|---:|---:|
| xsparser:Q3/Q12 | 477 | 500 | | 23 | |
| xsparser:Q5 | 297 | 297 | | | |
| if-contains | 161 | 177 | | 16 | |
| xsparser:Q66 (new) | – | 159 | | 132 | +27 |
| unattributed | 195 | 121 | 24 | | −50 |
| xsparser:Q14c (new rule) | – | 89 | | 87 | +2 |
| cascade | 1,248 | 75 | 1,168 | | −5 |
| xsparser:Q32 | 49 | 70 | | 21 | |
| xsparser:Q59 (new) | – | 69 | | 67 | +2 |
| xsparser:Q44 | 55 | 55 | | | |
| xsparser:Q26 | 37 | 37 | | | |
| xsparser:Q49 | 36 | 36 | | | |
| xsparser:Q22 | 32 | 32 | | | |
| xsparser:Q24 | 27 | 27 | | | |
| xsparser:Q53 (new) | – | 22 | | 22 | |
| xsparser:Q65 (new) | – | 20 | | 5 | +15 |
| xsparser:Q16 | 18 | 18 | | | |
| xsparser:Q48 | 33 | 16 | 27 | 8 | +2 |
| xsparser:Q39 | 14 | 14 | | | |
| xsparser:Q23 | 12 | 12 | | | |
| if-region | 10 | 12 | | 2 | |
| xsparser:Q40 | 6 | 12 | | 6 | |
| xsparser:Q67 (new) | – | 10 | | 10 | |
| xsparser:Q14a | 9 | 9 | | | |
| xsparser:Q19 | 9 | 9 | | | |
| xsparser:Q62 (new) | – | 9 | | 9 | |
| xsparser:Q27 / Q46 / Q51 | 8 / 8 / 8 | 8 / 8 / 8 | | | |
| xsparser:Q55 (new) | – | 8 | | 8 | |
| xsparser:Set( (new) | – | 8 | | 8 | |
| xsparser:Q50 | 7 | 7 | | | |
| xsparser:Q54 (new) | – | 7 | | 3 | +4 |
| xsparser:Q38 / Q42 | 6 / 6 | 6 / 6 | | | |
| xsparser:Q28 / Q13 / Q41 | 5 / 4 / 4 | 5 / 4 / 4 | | | |
| xsparser:Q52 (new) | – | 4 | | 4 | |
| xsparser:Q4 | – | 3 | | | +3 (R890, the 3 changed lines) |
| xsparser:Q47 / Q57 / Q64 (new) | – | 2 / 2 / 2 | | 2 / 2 / 2 | |
| xsparser:Q43 | 1 | 1 | | | |
| **Total** | **2,782** | **2,000** | **1,219** | **437** | 0 |

Transitions of known entries: unattributed → Q66 27 (the R2 §6.3 `SET DEFAULT TO` blocks of ATagInfoTests, CommandTests,
IndexOnTrimTests, MiscTests, the C431 `GETSET` UDC block, SetDateCommandTests / R915 FOR blocks whose NEXT a `locate for` UDC
block took), unattributed → Q65 15 (C592 `NULL_STRING) AS USUAL`, R690/R803 `NIL OUT USUAL`, `Array.prg` `_adjustArguments`),
unattributed → Q54 4 (VFP `FoxArraytests` ENDFOR), cascade → Q4 3 (R890, §6.2), unattributed → Q14c 2 (`FileIOTestsprg`,
DbcSupport), unattributed → Q48 2 (DbfCdxTests/DbfTests `nCounter`, the Q48-shaped lines of W3 §4.2), cascade → Q59 2
(DbfCdxTests/DbfTests `aBytes`).

The 1,219 **fixed** entries are all gone (none frozen): `cascade` 1,168 (the LOCAL FUNCTION files: DbfCdxTests 760, DbfTests 198,
ArrayTests 135, VO MiscTests 60, plus DT.prg 9, CompilerSupport 4, R753 1, WorkareasWindow 1; Task 5), Q48 27 (CopyToTests 9,
CursorToXmlTests 7, OtherTests 5, C904 4, TypeTests 2: the PRIVATE/PUBLIC class-variable lines are fields on both sides now, D1),
`unattributed` 24 (R890 5, ArrayTests 5, AXSqlRDD 5, VO MiscTests 5, WindApp, Icon, MemVar, TextRDD 1 each; the IS-VAR
designations of Task 4 and the R890 local procedure of Task 5).

### 4.2 What is left (the push-gate view)

Gate A (spec §2.1) wants only `xsparser:*` causes. After W4, 1,615 of 2,000 `M` lines carry one (W3: 1,168 of 2,782; recounted
from `report.json.gz`). The others:

- **if-contains 177, if-region 12**: the Q20/Q21 shapes of W0; the 18 new ones are members ending before an `#ifdef` region that
  the opaque lines used to hide (CdxBranchPage, Connection, DataBrowser, StandardDialog, CdxTagUpdate, CdxTreePage; XPP
  `Abstract.prg` XML doc in an `#if` region).
- **unattributed 121**: all `known` (W1/R2/W2 residue: local-level shapes, string escaping in local expressions, `C667`, `C431`,
  one-line class ends, `C556` FIXED). **No unattributed line is new.**
- **cascade 75**: all known: CursorToXmlTests 24 and CopyToTests 8 are the methods behind the Q67 stray END METHOD that lose their
  parent in XsParser (the cascade rule takes them before the Q67 rule, Ruling T9-6); C461 20 (Q29 nesting, invalid code), R835 8,
  R885 4, C667 4, R889 3 (XPP class syntax, W5), R828 2, C833 2 (FoxPro FOR EACH / `m.`). None is in a LOCAL FUNCTION file.
- **attributes 0, enum 0, member-kind retired.**

## 5. Runner changes

Task 6 narrowed Q48, Task 8 added the harness's `gone` rule; the rest is Task 9a (commits `19d2fca8a8`, `50b7c8feec`; README
cause list and known-exceptions table updated there).

### 5.1 Narrowed rules

- **Q48** (Task 6, D1): `IsMemberLineFieldSource` accepts only `^\s*STATIC\s+name` (not a modifier word); the AS/IS clause regexes
  are gone. The PRIVATE/PUBLIC lines are fields on both sides under D1, so 27 Q48 lines are fixed and 16 remain (the `STATIC
  nCounter` lines of DbfCdxTests/DbfTests and the existing STATIC lines). `Attribute_MemberLineField_RequiresAdapterStatementLine`
  changed with it (W3 concern 7 asked for that).

### 5.2 New causes (`CauseAttributor.cs`, tests in `CauseAttributorTests.cs`)

`StatementQuirk` runs after Q51 (the earlier rules keep their lines) and before `enum`/`cascade`(span)/`if-contains`; the Q4 form
runs right after the Q4 rule. `FileContext` now also holds the old `IdeFile` (blocks and locals). No `OldFacts` change, no new
allowlistable predicate (T9a §5.1).

| Cause | Rule (mechanism check) | Test |
|---|---|---|
| Q14c | Blocks ExtraInNew whose new block is a For block on a line starting `FOR LOCAL`/`FOR VAR`/`FOR IMPLIED` | `Attribute_ForDeclarationBlock_IsQ14c` |
| Q54 | Blocks Value diff of a block whose old last child is EndFor/Endsequence/EndTry on a line starting `ENDFOR`/`ENDSEQUENCE`/`ENDTRY`: that child missing in new, or closed true → false | `Attribute_OneWordEnd_IsQ54` |
| Q66 | an old command block (no new block at its start; UDC_KEYWORD token, or unclosed Set block on a `SET name` line): its Blocks MissingInNew; and a children[i] (old none) / closed false → true diff of a block B with such a block between B's token and B's last new child. An unclosed `SET(` call block in that position gives `xsparser:Set(` | `Attribute_CommandLineBlock_IsQ66` |
| Q52 | Locals MissingInNew `TO` whose old line starts `CATCH TO`; ExtraInNew on a `CATCH TO` line where the old owner has a `TO` local on that line | `Attribute_StatementLocals_AreQ52Q53Q55Q57Q64` |
| Q53 | Locals ExtraInNew on a CATCH line where the old owner has no local on that line and the old blocks (blocks pass) have a Catch child on that line | same test |
| Q55 | Locals ExtraInNew on a `BEGIN USING`/`BEGIN FIXED` line | same test |
| Q57 | Locals ExtraInNew x on a line with `IS NOT <type> VAR x` | same test |
| Q64 | Locals typeName diff whose old local's start line ends with a block-lambda opening (`{ =>`, `{\|a\| =>`, optional `//` comment) | same test |
| Q59 | Locals MissingInNew or Value diff of an owner that is not a LocalFunc/LocalProc, when one of the owner's old locals of that name at occurrence 0…k (k = the key's occurrence) lies inside a new LocalFunc/LocalProc of the owner (9a fix round: ExtraInNew excluded, occurrence bound) | `Attribute_LocalFunctionLocalsOfOwner_IsQ59`, `Attribute_OwnLocalBeforeLocalFunctionLocal_IsNotQ59` |
| Q47 | blockTokens[0].start diff with old first token INIT/EXIT and new PROCEDURE/FUNCTION (the `.type` diffs are entry 96) | `Attribute_StatementEntityQuirks_AreQ47Q62Q65` |
| Q62 | namespace diff of a LocalFunc/LocalProc whose New ends with "." + Old | same test |
| Q65 | parameters[k].* diff whose old default value is the new one plus a rest starting with `)` or IN/OUT/REF | same test |
| Q67 | span end / new END block-token diff of a type (or namespace) without old END tokens whose old end line is followed (after blank lines) by an `END METHOD/ACCESS/ASSIGN/CONSTRUCTOR/…/FUNCTION/PROCEDURE` line | `Attribute_TypeClosedByStrayEnd_IsQ67` |
| Q4 (local-function form) | span end diff of a type member (not a local function) whose next old entity is a LocalFunc/LocalProc and whose old stop is at or after the parent type's last END token | `Attribute_EndOverParentEndBehindLocalFunction_IsQ4` |

Every rule has a negative case in its test (a plain FOR, a lost NEXT, no command block, a CATCH without Catch child, `IS Foo VAR
g`, the local outside / the local function's own locals, a Method namespace, `1 + 2` vs `1`, a following `METHOD N()`, an old end
before END CLASS → `unattributed`). On the corpus the 360 unattributed new lines of w4 became Q66 132, Q14c 87, Q59 67, Q53 19
(+3 that were if-contains), Q67 10, Q62 9, Set( 8, Q55 8, Q65 5, Q52 4, Q54 3, Q47 4 (2 now allowlisted by entry 96), Q57 2, Q64
2 (T9a §5.1).

### 5.3 Allowlist entry 96, harness known exceptions and the `gone` rule

- **Entry 96** (Ruling T9-5, no `when`): `{"files":"**","area":"Entities","entityKind":"Procedure","field":"blockTokens[0].type",
  "rule":"Value","old":"INIT|EXIT","new":"PROCEDURE"}`, reason Q47; matches the 2 R897 diffs (`init procedure Input`, `exit
  procedure Output`). The `.start` field of the same tokens cannot be expressed by old/new/delta and keeps the Q47 cause rule.
  `oracle-allowlist.json` stays empty (no ANTLR-wrong disagreement found).
- **Known exceptions** (Ruling T9-4, W3 Ruling T7-1 precedent): the 17 unconfirmed lines of Ruling T8-1 are Q11 (old end at an
  `#endregion`/`#include` line), not the quirk of the entry that takes them: `XSharp.RT/Types/ArrayBase.prg` (entries 44, 49),
  `Binary.prg`, `Currency.prg`, `WinBool.prg`, `WinDate.prg` (44, 49, 54), the last constructor each (old end lines 486, 284, 488,
  147, 224 are `#endregion`, revealed by the THROW bodies, Ruling T1-3); `XSharp.VFP.UI/Column.prg` entries 34/36/38,
  `Column|Method|OnEditingControlShowing|0`, end at the `#include "FontProperties.xh"` line before END CLASS (revealed by the IS
  VAR pattern, Ruling T4-2). Known exceptions 20 → 37.
- **`gone` rule** (Task 8): a stale known exception prints `gone …` plus a `FAIL:` line and exits 1 unless `--allow-gone`. The
  gate run uses no `--allow-gone`.

The standing harness (`python -I -B src\Compiler\src\Compiler\XSharpSyntax.Diff\tools\when-entries-harness.py <run> <repo>`,
output `when-entries-confirmed.txt`) on final-tn and on w4fix: **exit 0**, `total X 10726  Y 10689  (known exceptions 37, not
confirmed 0)`, no `gone` line. Allowlisted 67,204 → 72,838 (+5,634): frozen `A` +305 (§6.1) and entry 96 +2; the rest are
diffs of the existing entries in members whose statements parse now (T9a does not break them down further).

## 6. Accepted entries

Every new or changed entry of w4c was reviewed (classes below, samples per class, all lines of the small classes and every
unattributed line of w4); the 150 files were then accepted one by one (`--files <f> --update-baseline --accept <f>`, all exit 0).
The per-file list with its entries and reasons is `phase1-evidence/sp2-w4/accepted-files.tsv`.

### 6.1 Frozen `A` lines (305 new, 0 changed)

All are `when` entries, confirmed by the harness except the 17 known exceptions of §5.3.

| Class | Entries | Reason |
|---|---:|---|
| Q34 (82) | 234 | `customAttributes` with leading trivia, newly compared because the members' statements parse now (`Usual.prg` operators 39, DbfCdxTests 15, DbfTests 14, SetFunctionsTests 11, the VFP function files, …) |
| Q3/Q12 | 32 | the last entity extended to EOF (VFP `ArrayFunctions`, `ClassFunctions`, `DebugFunctions`, `StringFunctions`, `UI/Assert`, DbBulk last functions; RT/Types last constructors) |
| Q14(a) | 15 | an entity before a pseudo entity (DbfCdxTests 9, Column 3, DbBulk, Form, Usual) |
| Q4 | 12 | the last member before another entity (C904, TypeTests fields, ArrayTests, VO MiscTests methods) |
| Q13 | 6 | `PUBLIC a, b` fields (OtherTests, TypeTests; class variables under D1) |
| Q17 | 4 | R832 |
| Q19 | 2 | SharedFileStream |

### 6.2 New and changed `M` lines (437 new, 3 changed)

| Cause | Lines | Files and reason |
|---|---:|---|
| Q66 | 132 | VFP.Tests SetDateCommandTests 60, TallyTests 28, CommandTests 24, OtherTests 8, IndexOnTrimTests 4, UdcCommandFixTests 4; R915 4: TRY/FOR blocks left open behind a `SET …`/`locate for` command block |
| Q14c | 87 | FOR LOCAL / FOR IMPLIED blocks XsParser does not open: DbfCdxTests 39, DbfTests 14, DbfNtxTests 6, GetWord 5, WorkareasWindow 3, CryptFunctionsTests 2, VO String 2, SDKCreator 2, 14 files with 1 (Rulings T4-2, T5-1) |
| Q59 | 67 | DT 22, DbfCdxTests 14, DbfTests 14, CompilerSupport 10, VO MiscTests 4, R753 2, WorkareasWindow 1 |
| Q3/Q12 | 23 | C363, C364, R860, SQLParser, MemVar, Connection, OleAutoObject 3 each, DbfNtx 2 (Method/Procedure last members, the R2 b-nx class; new ends checked: the last statement line) |
| Q53 | 22 | Helpers 4, MakeCategories (RtDocs + RtDocsChinese) 4, File 2, DBF 2, Workarea 2, AdsRDD, CoreDb, OOP, R708, RuntimeTests, RuntimeTestsNetCore, SQLStatement, Workareas 1 each |
| Q32 | 21 | C181, CdxTag, NtxOrder 7 each (`_getRecPos`, keyword-named REF parameter) |
| if-contains | 16 | CdxBranchPage, Connection, DataBrowser, StandardDialog 3 each, CdxTagUpdate, CdxTreePage 2 each |
| Q67 | 10 | CopyToTests 5, CursorToXmlTests 5 (class span end and END CLASS tokens) |
| Q62 | 9 | DbfCdxTests 3, DbfTests 3, ArrayTests, VO MiscTests, WorkareasWindow 1 each |
| Q55 | 8 | XDocument 2, C126, C127, DbBulk, AutoCloseMessageBox, Grid, VfpUIProvider 1 each |
| Set( | 8 | VFP MiscTests 4, StringTests 4 (TRY around `Set(Set.Path, …)`) |
| Q48 | 8 | DbfCdxTests 4, DbfTests 4 (`STATIC nCounter AS LONG` in `GetTempFileName`) |
| Q40 | 6 | OOP 2, C662, R753, DbcSupport, XideUnitTest 1 each |
| Q65 | 5 | C654 3, RT `Array.prg` (AFill) 2 |
| Q52 | 4 | R749 (2 missing `TO`, 2 extra `m`) |
| Q54 | 3 | C985 2 (ENDFOR), C968 1 (ENDSEQUENCE) |
| if-region / Q47 / Q57 / Q64 | 2 each | XPP `Abstract.prg` (XML doc in an `#if` region); R897 (`blockTokens[0].start`); C948; DbcSupport 355, 442 |
| **changed**: Q4 | 3 | R890 `Foo\|Method\|Bar\|0` span.stop/endLine/endColumn: W3 baseline old 493 (EOS after END CLASS), new 436 (the method ended at the unsupported local procedure); now new 478 (`return c1`, the method's last statement, correct). XsParser's 493 is Q4: the next entity applies WithEnd(tokenBefore) across END CLASS (XsParser.prg:250-268) to the member that owns the last local entity |

No new `cascade` or `unattributed` line.

### 6.3 Unsupported+ (16 entries in 14 files) and V (1 new)

- C461 `'?' in QoutStatement` 0→1 (invalid crash-test `?bbb`, W5).
- `command (…)` C831 1→4, C913 1→4, ReplaceScopeTests 4→7 and UdcCommandFixTests `SET` 4→5: UDC lines, Not in W4; more diffs fall
  into them now that the bodies parse.
- `entity: statement or expression at entity level` C861 0→3 (invalid `CLOSE` after END FUNCTION, renamed from QMARK), OtherTests
  0→3, TypeTests 0→3 (D1: the PUBLIC/PRIVATE line ends the method body).
- C910 Ctrl-Z 0→3 (pre-existing lexer limitation); R749 `'.'` 4→5 (FoxPro `m.x`); `Usual.prg` `IIF`/`_DATEVALUE` and
  `StringFunctions.prg` `NEXPRESSION` 0→1 (double casts, W5).
- CopyToTests/CursorToXmlTests `entity: END METHOD` 0→3 and CopyToTests `'(' in FieldDeclaration` 0→9 (D1: `PUBLIC aValues(3,3)`
  is a class variable; FoxPro dimensions are out of SP2 scope).
- **V new 1**: `src/Runtime/XSharp.RT/Functions/Memo.prg` ok/error, first new error at the typed literal array `<OBJECT>{…}` after
  THROW: the W3 Ruling T2-1 gap (W5), revealed by Task 1 (Ruling T1-3). Accepted with that reason; not oracle-allowlisted (ANTLR
  is right).

### 6.4 Review

Every class was checked against the source on samples, the small classes and every unattributed line of w4 completely, and the
known-line transitions of §4.1 one by one (T9a §5.1, §7). The new ends of the 23 Q3/Q12 Method/Procedure lines are the last
statement lines (no adapter error); the old ends of the 17 known exceptions are `#endregion`/`#include` lines (§5.3). The Task 9 inputs (`task-9-inputs.md`) were all
resolved: the LOCAL FUNCTION cascade lines are gone, the opaque-line deltas of Tasks 1–5 got the causes above, the
`#endregion`/`#include` end class is Q11 (§5.3), Memo.prg is accepted, the 20 W3 error/ok files and C884/R873 agree, C904/C974
agree. **No line was found where the new parser or the adapter is wrong**, so every file was accepted.

## 7. Oracle start set

final-tn, 2,358 files:

| ANTLR | New parser | Files (W3) |
|---|---|---:|
| ok | ok | 2,033 (1,641) |
| ok | error | 193 (585) |
| error | ok | 0 (20) |
| error | error | 132 (112) |

Disagreements 193 = `V` lines; allowlisted 0. First-error ordinals of the 132 error/error files: equal 87, different 45 (W3 65 / 47).
Transitions W3 → W4: ok/error → ok/ok 393, error/ok → error/error 20, ok/ok → ok/error 1 (`Memo.prg`).

### 7.1 By the new parser's first diagnostic (193 "ANTLR ok, new error")

From `report.json` `newFirstDiagnostic`, grouped as in W3 (XS1003 by message, XS1073 by the token's first word); full list in
`oracle-first-diagnostic.txt`:

| First diagnostic | Files (W3) | Content | Wave |
|---|---:|---|---|
| XS1003 `'identifier' expected` | 116 (329) | located for 111 with a scratch tool (Compiler-mode parse, first diagnostic by position): typed literal arrays `<T>{…}` about 96 (W3 Ruling T2-1) plus the 5 files whose typed array sits in an include (`FlexRDD.xh`: DbfFpt, DbfMemo, DbfMemoCdx) or after THROW (`Memo.prg`); the rest: generic calls `OfType<T>()`/`GenericTest<T>()` 5, `{ \|x\|, …}`, `(c)->`, `::Pos`, `:&fld`, `obj.&prop`, `[ParamArray]` in a constructor, `List<STRING> AS`, `List<INT>[]{2}`, tuple `LOCAL {a, b, c}`, `InvokeMember( NULL, …` | W5 |
| XS1003 `')' expected` | 31 (53) | casts `(T PTR) @x`, `(STRING)value` in arguments, `?:` in arguments, `global::` attributes, `(a := b, c)` expression lists | W5 |
| XS1073 unexpected `?` | 24 (11) | null-conditional `?:`; grew by files that reach further now | W5 |
| the rest, 1–2 files each | 22 | double casts (`(T) (OBJECT) x`: ODW, OWND, SELF, VALUE, OITEM, LI, DBINFO, AFIELD, …), `GLOBAL::`, `EXPORT LOCAL`, `ARRAY OF`, `GETSTATE`, `FROM … IN` LINQ, `StackAlloc`, `Tuple(…)`, `AWAIT … {=>` | W5 |
| XS1073 unexpected `VAR` | **0** (130) | | |
| XS1003 `'TO' expected` | **0** (17) | | |
| XS1073 unexpected `{` | **0** (17) | | |
| `'}' expected`, `KFIELDINFOTYPE`, `KWHERE`, `NMODE`, `NTYPE`, `O`, `UREL`, `URELATION`, `USCOPE` | **0** (11) | | |
| **Total** | **193** (585) | | |

Of W3's 585 ok/error files 393 agree now (`'identifier' expected` 218, `VAR` 111, `')' expected` 24, `{` 16, `'TO' expected` 13,
11 others); 192 still fail, 44 of them at a later first diagnostic (`VAR` → `'identifier' expected` 10 / `?` 4 / 5 others;
`'identifier' expected` → `?` 8 / `')'` 6 / SELF 1; `'TO' expected` → `'identifier' expected` 4; `')'` → `'identifier' expected`
4 / `?` 1; `{` → `'identifier' expected` 1). No first diagnostic is caused by a W4 construct (checked on the 111 located files:
where the line holds one — `FOREACH IMPLIED x IN <INT>{1,2}`, `PRIVATE x := <STRING>{…}` — the error is at the typed literal
array).

### 7.2 D1 and the memvar pragma

- **The 20 W3 "ANTLR error, new ok" files** (C673, C688, C697, C703, C704, C707, C770, C793, C802, C810, C813, C814, C865, C873,
  C902b, C914, R721, R842, R864, R868; W3 §7.2, including the 5 W3 V lines of Rulings T2-4/T5-3/T8-2) are all error/error now:
  without memvars a Compiler-mode parse reports XS9002 "the memvar statement 'PRIVATE' needs the memvar option" on the keyword
  (Ruling T6-3), as ANTLR has no `memvardecl` then. Their first-error ordinals differ in 11 of the 20 files (T6 oracle smoke): ANTLR
  ends the function at a MEMVAR/PUBLIC line and reads it as a valid file-wide declaration (`filewidevar`), so its first error is the
  next statement line, while the new parser reports the keyword (the C1 verdict agrees; Ruling T6-6 records the shape).
- **C884, R873** (revealed by Task 2's TRY parse, ANTLR errors at a PRIVATE/memvar line): error/error, no V line.
- **C904, C974** use `#pragma options("memvar", on)` with PUBLIC lines in a type method / function. Without the pragma they would
  have been new ok/error V lines; Ruling T6-1 made the Compiler-mode memvar decision honour the pragma per position as ANTLR's
  `HasMemVars` does (`Options.HasOption(CompilerOption.MemVars, context, PragmaOptions)`, evaluated per green token from its source
  lexer token, T6 fix rounds 1–2). Both are ok/ok. Ide mode stays on the parse options (XsParser evaluates no pragma); a
  Compiler-mode tree with memvar pragmas reparses fully (outcome `MemvarPragmas`). A pragma between two statements of one body is
  Ruling T6-7 (W5).

## 8. Decision D1 and its effect

D1 (plan, `decision-d1.md`; approved with the plan, Ruling P2): the new parser follows the compiler's `HasMemVars` rule.
MEMVAR/PARAMETERS/PRIVATE/PUBLIC statements are always `MemvarDeclarationStatementSyntax` (lossless IDE tree); without memvars a
Compiler-mode parse reports one diagnostic on the keyword, and inside a **type member body** a `PRIVATE`/`PUBLIC name` line is a
class variable that ends the body (ANTLR and XsParser agree: `classvars`). With memvars they are statements everywhere. The runner
and the oracle keep memvars off (as XsParserBaseline).

Effect (Task 6, T9a):

| Where | Before W4 | After W4 |
|---|---|---|
| Oracle "ANTLR error, new ok" | 20 files | 0 (all error/error, §7.2) |
| Q48 lines | 33 (STATIC, PRIVATE and PUBLIC class-variable lines) | 16 (only STATIC: a static local for ANTLR, a field for XsParser); 27 fixed, 8 new `STATIC nCounter` lines revealed by the LOCAL FUNCTION fix |
| `PRIVATE` / `PUBLIC` / `FIELD` unsupported rows | 6/2, 9/2, 33/6 | 0 |
| New unsupported rows (FoxPro test files) | – | `entity: END METHOD` 6/2, `'(' in FieldDeclaration` 9/1, statements at entity level in OtherTests/TypeTests 3+3: `PUBLIC aValues(3,3)` is a class variable that ends the method, its `END METHOD` is stray |
| Q67 | – | 10 `M` lines (CopyToTests, CursorToXmlTests: the stray END METHOD pops XsParser's class) plus 32 `cascade` lines (Ruling T9-6) |
| Fixtures | `field_lines` 2 expected-unsupported pins (PRIVATE/PUBLIC), `vo_init_filewide` 3 (MEMVAR/FIELD in a VO class, W3 Ruling T5-1) | `field_lines.prg` reshaped to keep a Q48 STATIC case (Ruling T6-5); all 5 pins gone; MEMVAR/FIELD among type members are `FileWideVariableDeclaration` members that end nothing |

The memvar locals: FIELD statements give one local per name (XsParser.ParseFieldStatement: USUAL, As, shared span; golden
`vo_memvars`); memvar statements give locals only when the tree was parsed with the memvar option (XsParser calls
ParseXBaseDeclarationStatement only with SupportsMemVars), covered by a unit test through `XsIdeAdapter.Build(tree, options)`.

## 9. Quirks, node shapes, goldens and fixtures

### 9.1 New quirks (catalogue R1 appendix B, R2 §8, W0 §4.1, W1 §8.1, W2 §8.1, W3 §8.1)

| Quirk | Description | Source | Evidence | Decision |
|---|---|---|---|---|
| **Q52** | `CATCH TO x` (old form) declares a local named `TO` | XsParser.ParseBlockMiddle (`CASE CATCH WHEN IsId(La2)`) takes the token after CATCH | fixture `statements_try_q52_q53.prg` (METHOD Bare); corpus R749 `CATCH TO m.e` 4 `M` | not reproduced; fixture entries; cause `xsparser:Q52` |
| **Q53** | CATCH local lost in XsParser's locals pass (trigger: TRY first after ELSE/ELSEIF/FOREACH/an OUT line, and other line-consuming paths) — wording widened by Ruling T9-3 | the locals pass (Parse with lLocals) runs ParseBlock and then ParseStatement on a line; when the line was already read to its EOS (ReadLine after ELSE/ELSEIF/CASE, ParseForLocalDeclaration on FOREACH), ParseStatement takes the next line without ParseBlock, so the TRY pushes no block and its CATCH declares nothing | fixture `statements_try_q52_q53.prg` (FUNCTION Lost); corpus 22 `M`: 18 with the documented trigger (ELSE/ELSEIF: Helpers, File, CoreDb, AdsRDD, DBF; FOREACH: MakeCategories ×2, RuntimeTests, RuntimeTestsNetCore; an OUT line: Workareas, OOP), 4 without a reproduced trigger (R708 `Wait` UDC line before the CATCH, `Workarea.prg`:1072 and :213, `SQLStatement.prg`:409); in all 22 the old blocks pass has the Catch child, the locals pass none | not reproduced; fixture entry; cause `xsparser:Q53` (mechanism by evidence, Ruling T9-3) |
| **Q54** | ENDTRY / ENDSEQUENCE / ENDFOR accepted in every dialect | XsParser's VS lexer; the compiler's lexer knows ENDTRY only in FoxPro, ENDSEQUENCE only in XBase++ | corpus C968 `ENDSEQUENCE`, C985 `ENDFOR` (Core), VFP `FoxArraytests` ENDFOR: 7 `M` | the new parser follows the compiler's lexer (Ruling T2-1); cause `xsparser:Q54` |
| **Q55** | no locals for BEGIN USING / BEGIN FIXED declarations | `ParseStatement` calls `ParseForLocalDeclaration` (which has a BEGIN USING branch) only for FOR/FOREACH | fixture `statements_switch_q55_q56.prg` (METHOD Run); corpus 8 `M` (C126, C127, DbBulk, AutoCloseMessageBox, Grid, VfpUIProvider, XDocument ×2) | not reproduced; the adapter declares the names in the shape of XsParser's unreachable code; cause `xsparser:Q55` |
| **Q56** | a lone END does not close WITH; the enclosing IF loses its ENDIF | FormattingRules `WITH,END WITH` (no `?`), KeywordMatchesBlock | fixture `statements_switch_q55_q56.prg` (FUNCTION Fill); no corpus line | not reproduced; 3 fixture entries |
| **Q57** | no local for `IS NOT T VAR x` | ParseForInlineLocals: ParseTypeName takes the NOT as the type | fixture `statements_declarations_q14_q57.prg` (FUNCTION Negated); corpus C948 2 `M` | not reproduced; cause `xsparser:Q57` |
| **Q58** | line scope of the inline scan: a line with OUT anywhere goes only through ParseForInlineLocals (`LOCAL ok := TryParse(s, OUT VAR n)` declares only `n`); LOCAL/VAR/FOR lines are never scanned for IS designations | XsParser.prg ~3013 | no fixture; no own corpus line (its OUT-line effect is the Q53 trigger of Workareas/OOP) | not reproduced (Ruling T4-3) |
| **Q59** | a member also gets the locals of its local functions, and same-named locals shift their occurrence numbers | SourceWalker.ParseLocals reads the member's whole text | fixture `local_functions_q59_q62.prg` (FUNCTION Load); corpus 69 `M` (DT.prg `_CToDt_YearAtTheEnd`, CompilerSupport `__FieldGetWa2`/`__FieldSetWa2`, DbfCdxTests/DbfTests `DoFptTest`/`VariousDbtTests`, VO MiscTests, R753, WorkareasWindow) | not reproduced (locals go to the LocalFunc/LocalProc entity only); cause `xsparser:Q59` |
| **Q60** | a FUNCTION/PROCEDURE/METHOD whose last entity is a local function keeps only its header range (and no locals) | the end-of-file rule looks only at the last entity of the EntityList | fixture `local_functions_q59_q62.prg` (FUNCTION Tail); no corpus line | not reproduced; 4 fixture entries |
| **Q61** | a block open around a local function loses its later children (LOOP, ENDDO, END GET) | XsParser clears its block stack at every entity and entity END line | unit tests only (`Adapter_Blocks`, `Adapter_ConstructorAndAccessor`); no fixture, no corpus line | not reproduced |
| **Q62** | a local function's Namespace misses the namespaces around its type | Namespace set to CurrentEntity:FullName in the main loop, before the post loop gives the types their namespace | fixture `local_functions_q59_q62.prg` (METHOD Run of CLASS Holder in BEGIN NAMESPACE); corpus 9 `M` | not reproduced; cause `xsparser:Q62` |
| **Q63** | an `END FUNCTION`/`END PROCEDURE` closes only a local function of the same kind; otherwise XsParser ends the local entity before the line and closes the enclosing FUNCTION/PROCEDURE with it | XsParser.prg:337-345 | no fixture, no corpus line | not reproduced (Ruling T5-2: `END funcproctype` in XSharp.g4); Q67's local-function case (Ruling T9-2) |
| **Q64** | the AS type behind a block lambda's / multi-line codeblock's closing `}` is lost (locals: the dialect's missing type; class variables: USUAL) | XsParser reads declarations line by line | fixture `initializers_lambdas_q64.prg` (3 entries), pin `Adapter_Q64_TypeBehindBlockLambda`; corpus DbcSupport.prg:355, 442 (`LOCAL lOk := DbcManager.DoForDatabase({ => … }) AS LOGIC`: old OBJECT, new LOGIC) | not reproduced; cause `xsparser:Q64` (Ruling T7-1) |
| **Q65** | a parameter default value runs past the closing `)` of the list to the end of the line or to the AS behind it, and IN/OUT/REF behind a default are swallowed (paramKind 0) | ParseParameterList reads the default with ParseExpressionAsTokens (XsParser.prg:2538, 2790-2826), which stops only at AS, IS or a comma at nesting 0; the `)` takes the nesting to −1 | corpus 20 `M`: C654 `FUNCTION Test2(n := -2L)` old `-2L)` new `-2L`; RT `Array.prg` `AFill(…, uValue := NIL IN USUAL, …)`; known lines C592 `NULL_STRING) AS USUAL`, R690/R803 `NIL OUT USUAL`, `Array.prg` `_adjustArguments` | cause `xsparser:Q65` (Ruling T9-2) |
| **Q66** | a UDC/SET command line opens an XsParser block that never closes (`SET DEFAULT TO x`, `SET DEVICE TO …`, `SET CENTURY ON` a SET accessor block; `locate for …` a FOR block), so the enclosing block's middle and END keywords no longer match and are lost | ParseBlock (XsParser.prg:1144-1170), GetNextKeyword :1126 after ParseUdcTokens | corpus 159 `M` (132 new, 27 known: the R2 §6.3 `SET DEFAULT TO` b-nx class without a number until now): `XSharp.VFP.Tests/CommandTests.prg`:34-46, `OtherTests.prg`:180-197, `R915.prg`:26-27; plus 8 `xsparser:Set(` lines (a `Set(Set.Path, …)` call block) | cause `xsparser:Q66` / `xsparser:Set(` (Ruling T9-2) |
| **Q67** | an `END <member>` line with no open entity of that kind pops every entity on XsParser's entity stack and ends each before the line | XsParser.prg:329-350 (the DO WHILE loop) | corpus `XSharp.VFP.Tests/CopyToTests.prg` (old class end line 113, the line before `END METHOD` at 115), `CursorToXmlTests.prg` (class end 221, END METHOD 223): 10 `M` (class span end and END CLASS tokens), the namespaces' known Q26 `A` lines, 32 known `cascade` lines of the parentless methods | cause `xsparser:Q67`; its own number with Q63 as its local-function case (Ruling T9-2) |

Next free: **Q68**. Existing quirks newly applied: Q14(c) (FOR LOCAL / FOR IMPLIED blocks: its first fixture entry, Task 4, and the
cause `xsparser:Q14c`, 89 lines), Q47 (allowlist entry 96 and the `.start` cause), Q48 (narrowed to STATIC, §5.1), Q4 (the
local-function form, R890; fixture entries in `field_lines`, `vo_init_filewide`, `initializers_lambdas`, `local_functions_q59_q62`),
Q11 (the 17 known exceptions), Q3/Q12, Q32, Q40, Q34, Q13, Q17, Q19, Q14(a) (corpus lines revealed by the parsed bodies, §6), Q5
(fixture `vo_local_functions`), Q28 and Q40 (fixture `local_functions_q59_q62`).

### 9.2 Node shapes and kinds

Kinds per Ruling P1 (sequential per range in task order; the plan's per-task numbers were indicative, T3 needed 13 statement-range
kinds; kind values are not persisted, goldens dump kind names): statements 1116–1144, expressions 1218–1225; the declaration range
(from 1057) is unused in W4.

| Task | Kind (number) | Node and slots |
|---|---|---|
| 1 | ExitStatement 1116, LoopStatement 1117, BreakStatement 1118 | `JumpStatementSyntax` (multi-kind): Keyword, Expression? (BREAK only), Eos |
| 1 | ThrowStatement 1119 | `ThrowStatementSyntax`: ThrowKeyword, Expression?, Eos |
| 1 | NopStatement 1120 | `NopStatementSyntax`: NopKeyword, OpenParenToken?, CloseParenToken?, Eos |
| 1 | YieldReturnStatement 1121, YieldBreakStatement 1122 | `YieldStatementSyntax` (multi-kind): YieldKeyword, ReturnKeyword?, VoidKeyword?, Expression?, BreakKeyword? (BREAK or EXIT), Eos |
| 2 | TryStatement 1123 | `TryStatementSyntax`: TryKeyword, Eos, Block, Catches, Finally?, End |
| 2 | CatchClause 1124 | `CatchClauseSyntax`: CatchKeyword, ToKeyword?, Identifier?, AsKeyword?, Type?, WhenKeyword?, Filter?, Eos, Block |
| 2 | FinallyClause 1125 | `FinallyClauseSyntax`: FinallyKeyword, Eos, Block |
| 2 | SequenceStatement 1126 | `SequenceStatementSyntax`: BeginKeyword, SequenceKeyword, Eos, Block, Recover?, Finally?, End |
| 2 | RecoverClause 1127 | `RecoverClauseSyntax`: RecoverKeyword, UsingKeyword?, Identifier?, Eos, Block |
| 2 | RepeatStatement 1128 | `RepeatStatementSyntax`: RepeatKeyword, Eos, Block, UntilKeyword, Condition, UntilEos (a missing UNTIL gives two diagnostics, Ruling T2-3) |
| 3 | SwitchStatement 1129 | `SwitchStatementSyntax`: BeginKeyword? (BEGIN or DO), SwitchKeyword, Expression, Eos, Sections, End |
| 3 | CaseSwitchSection 1130, TypeCaseSwitchSection 1131, OtherwiseSwitchSection 1132 | `SwitchSectionSyntax` (one node, three kinds): CaseKeyword?, OtherwiseKeyword?, Value?, Identifier?, AsKeyword?, Type?, WhenKeyword?, Filter?, Eos, Block |
| 3 | LockStatement 1133, UsingStatement 1134, FixedStatement 1135, ScopeStatement 1136, CheckedStatement 1137, UncheckedStatement 1138, UnsafeStatement 1139 | `BlockStatementSyntax`: BeginKeyword, Keyword, AwaitKeyword?, Expression?, Declaration?, Eos, Block, End |
| 3 | VariableDeclaration 1140 | `VariableDeclarationSyntax`: LocalKeyword?, VarKeyword? (VAR or IMPLIED), Declarators (`VariableDeclaratorSyntax`), AsKeyword?, Type? |
| 3 | WithStatement 1141 | `WithStatementSyntax`: WithKeyword, Expression, AsKeyword?, Type?, Eos, Block, End |
| 3 | ImplicitMemberAccessExpression 1218 | `ImplicitMemberAccessExpressionSyntax`: OperatorToken (`:` or `.`), Name |
| 4 | IsPatternExpression 1219 | `IsPatternExpressionSyntax`: Expression, IsKeyword, NotKeyword? (FOX_NOT in every dialect), Type?, NullKeyword?, VarKeyword?, Designation? (token); IS no longer builds a `BinaryExpressionSyntax` |
| 4 | AsTypeExpression 1220 | `AsTypeExpressionSyntax`: Expression, AsTypeKeyword, Type; ASTYPE no longer builds a `BinaryExpressionSyntax` |
| 5 | LocalFunctionStatement 1142 | `LocalFunctionStatementSyntax` (14 slots): Modifiers (UNSAFE, ASYNC), LocalKeyword, Keyword (FUNCTION or PROCEDURE), Identifier, TypeParameterList?, ParameterList?, AsKeyword?, ReturnType?, ConstraintClauses, CallingConvention?, ExpressionBody?, Eos, Body, End (required; a missing END line is a missing END keyword) |
| 6 | MemvarDeclarationStatement 1143 | `MemvarDeclarationStatementSyntax`: Keyword (MEMVAR, PARAMETERS, PRIVATE or PUBLIC), Variables (`MemvarDeclaratorSyntax` of W3), Eos |
| 6 | FieldStatement 1144 | `FieldStatementSyntax`: FieldKeyword, Fields (`IdentifierNameSyntax`), InKeyword?, Alias?, Eos |
| 7 | ObjectInitializerExpression 1221, CollectionInitializerExpression 1222 | abstract `InitializerExpressionSyntax` (OpenBraceToken, CloseBraceToken) with `ObjectInitializerExpressionSyntax` (OpenBraceToken, Members, CloseBraceToken) and `CollectionInitializerExpressionSyntax` (OpenBraceToken, Elements, CloseBraceToken) |
| 7 | MemberInitializer 1223 | `MemberInitializerSyntax`: Name (`IdentifierNameSyntax`), AssignToken, Value |
| 7 | AnonymousObjectCreationExpression 1224 | `AnonymousObjectCreationExpressionSyntax`: ClassKeyword, OpenBraceToken, Members, CloseBraceToken |
| 7 | AnonymousMember 1225 | `AnonymousMemberSyntax`: Name?, AssignToken?, Expression |

Changed shapes (the Global Constraints list):

- `LambdaExpressionSyntax` (Task 7): + `Eos?` and `Block?` (`StatementBlockSyntax`) between Body and CloseBraceToken; Body is null
  for a block lambda.
- `CodeblockExpressionSyntax` (Task 7): + `Eos?` and `Block?` between Expressions and CloseBraceToken; Expressions empty for the
  block form.
- `ObjectCreationExpressionSyntax` (Task 7): + `Initializer?` (`InitializerExpressionSyntax`) after CloseBraceToken.
- `ArgumentSyntax` (Task 4): RefKindKeyword?, + VarKeyword?, Identifier?, AsKeyword?, Type?, then Expression? (null for `OUT VAR
  x` / `OUT x AS T`; `OUT NULL` keeps the NULL literal).
- `ForStatementSyntax` (Task 4, 15 slots): ForKeyword, LocalKeyword?, VarKeyword? (IMPLIED or VAR), Variable, AssignToken,
  InitialValue, AsKeyword?, Type?, ToKeyword, FinalValue, StepKeyword?, StepValue?, Eos, Statements, End; `DeclarationKeywords`
  removed; one slot set for the plain and the declaration forms (Ruling T4-1).
- `ForeachStatementSyntax` (Task 4): ForeachKeyword? (now optional), ForKeyword?, EachKeyword?, AwaitKeyword?, VarKeyword?,
  Identifier, AsKeyword?, Type?, InKeyword, Container (renamed from Collection), Eos, Statements, End; `DeclarationKeywords`
  removed; `FOREACH LOCAL x` is no longer accepted (not in the grammar).
- `LocalDeclarationStatementSyntax` (Task 4): + `UsingKeyword?` in front of Keywords.
- Other model changes: `XsGreenToken` has an `isUnexpected` flag (`IsUnexpected`, `AsUnexpected()`, the XS9002 memvar mark, Task 6);
  `FileWideVariableDeclarationSyntax` may stand among a type's members (MEMVAR/FIELD, Task 6); `XsReparseOutcome.MemvarPragmas`
  (Task 6). Parser state: `_keywordAsNameAt` (Ruling T1-1, also REPEAT, PRIVATE, PUBLIC), `_localFunctionDepth` /
  `IsInLocalFunctionBody` and the local-function events of the nested-type scan (`TypeScanEvents`, Task 5), the memvar table
  `memvarsAt` (Task 6), `_unclosedBlockStop` (the virtual missing EOS of an unclosed block lambda, Task 7); `ParseSignature` shared
  by functions, methods and local functions (Task 5).

Hand-written factory calls (the three in `XsLanguageParser.Expressions.cs`, Task 7), `TreeDump.Shape` (every task) and the tests
were updated in the tasks that changed the nodes; `TestTrees` and `XsIncrementalParser.WithMembers` needed no change (neither builds
or rebuilds these nodes; WithMembers only rebuilds member containers).

### 9.3 Goldens and fixtures

Every regeneration (Tasks 1–7, all goldens with the existing old side) left the committed goldens byte-identical except:

- **changed**: `field_lines.old.json` (Task 6: the fixture was reshaped so it keeps a Q48 STATIC case under D1, Ruling T6-5).
- **new fixtures with goldens** (35 → 49): `statements_jump.prg` (T1); `statements_try.prg`, `vo_statements_sequence.prg`,
  `statements_try_q52_q53.prg` (T2); `statements_switch.prg`, `statements_switch_q55_q56.prg` (T3); `statements_declarations.prg`,
  `statements_declarations_q14_q57.prg` (T4); `local_functions.prg`, `vo_local_functions.prg`, `local_functions_q59_q62.prg`
  (T5); `vo_memvars.prg` (T6); `initializers_lambdas.prg`, `initializers_lambdas_q64.prg` (T7). The `_qNN` fixtures hold only
  quirk members (split-fixture precedent of `vo_classes_q29` / `member_signatures_q38`), each with a new-side pin test
  (`QuirkFixture_NewSide*`, `Adapter_Q64_TypeBehindBlockLambda`).

`fixture-allowlist.json` 342 → 380 (net +38: 45 entries new or rewritten, 7 removed or rewritten — Task 6 rewrote the 4 Q48
`field_lines` entries, Task 8 the reasons of 3 Q47 entries). New or rewritten by quirk: Q4 15, Q48 4, Q60 4, Q5 3, Q47 3, Q56 3,
Q64 3, Q52 2, Q14(c), Q28, Q40, Q53, Q55, Q57, Q59, Q62 1 each. `expected-unsupported.json`: 14 new empty entries; the
`field_lines` (2) and `vo_init_filewide` (3) pins removed (Task 6, D1), so all 49 entries are empty. No `.prg` fixture or golden
change in Task 8 or 9 (Task 8 reworded the reasons of 3 Q47 entries, above). The final fix wave changes no `.prg` fixture and no
golden either; it rewrites the reason of the Q53 entry of `statements_try_q52_q53.prg` (the ELSE / ELSEIF / FOREACH paths, widened
as Ruling T9-3 says) and adds two new-side pins of `local_functions_q59_q62.prg` (FUNCTION Make, LocalFunc Create).

## 10. Cost

Release builds, `XSharp.Syntax.Bench.exe --all --net48 --seed 4711`, pinned to the P-cores (`start "" /affinity FFFF /b /wait`
in a wrapper script), the two runs one after the other with nothing else running (before 03:42–04:18, after 04:18–04:53).
Before: a scratch worktree at `b6f4780783` in the session scratchpad (W3 §9 procedure: the bootstrap compiler `Artifacts\bin\csc`
copied in; XsParser is unchanged, so both builds take the same old-side Release DLLs `XSharp.VSParser`/`XSharp.CodeModel`, copied
from this branch's `Artifacts\bin\XsParserBaseline\Release` into a scratch folder passed as `VsExternalDir`, because
`Artifacts\Shared\Release` no longer holds them), removed afterwards with `git worktree remove --force` (untracked build output)
and `git worktree prune`. After: `50b7c8feec`. Both built with `msbuild src\Compiler\src\Compiler\XSharpSyntax.Bench\XSharpSyntax.Bench.csproj
-restore -p:Configuration=Release -p:Platform=AnyCPU "-p:SolutionDir=<root>\src\\" "-p:VsExternalDir=<scratch>\oldside-release\\"`
(exit 0; no change in the working tree). Evidence `bench-before.json`, `bench-after.json`.

| Measurement | Before W4 (`b6f4780783`) | After W4 (`50b7c8feec`) |
|---|---:|---:|
| **net48 incremental p95 with `GetParseDiagnostics`, aggregate (Gate 0, limit 10 ms)** | 3.139 | **2.090** |
| net48 `WithChangedText` p50 / p95 | 0.160 / 1.467 | 0.162 / 1.617 |
| net48 diagnostics only (`GetParseDiagnostics` after the edit) p50 / p95 | 0.179 / 0.389 | 0.025 / 0.150 |
| net48 edits over 10 ms (with diagnostics) of 2,000 / edits with a GC | 47 / 140 | 42 / 91 |
| net48 per document, with diagnostics p95: concat-core / concat-vo | 2.369 / 4.868 | 1.788 / 3.288 |
| net48 per document, `WithChangedText` p95: concat-core / concat-vo | 1.471 / 1.155 | 1.519 / 2.824 |
| net9 per document (`incremental.perDocument`), p95 / with diagnostics: Core 10k | 0.696 / 1.097 | 0.776 / 1.319 |
| net9 per document, p95 / with diagnostics: **VO 10k** (reported only; W3 after: 0.482 / 4.724) | 0.480 / 0.765 | 0.465 / **0.528** |
| net9 real-corpus 10k aggregate p95 / with diagnostics | 0.655 / 0.986 | 0.666 / 0.718 |
| **full parse new parser, net48 (ms)** | 3,313 | **3,320** |
| **lex + XsParser, net48, same run (ms)** | 10,715 | **9,933** |
| full parse new parser, net9 BenchmarkDotNet (ms) | 1,958 | 1,831 |
| ANTLR + transform, net9 (ms) | 73,135 | 71,831 |
| `codeAnalysisLoadMs` | 209.2 | 208.1 |
| net9 fallbackShare (real corpus) | 0.0095 | 0.0095 |
| bench runtime (s) | 2,133 | 2,084 |

**Gate 0** (spec §2.1 item 3): incremental p95 2.09 ms < 10 ms; full parse 3,320 ms ≤ lex + XsParser 9,933 ms. **Pass.** The
before column is the W3 final parser measured again (W3 §9 measured it at 3.327 ms / 3,247 ms; the spread of the net48 aggregate
between runs of nearly the same parser is about 0.3 ms). The aggregate improves by more than that spread, and the diagnostics-only
numbers say where: the `GetParseDiagnostics` walk after an edit fell from p50 0.18 / p95 0.39 ms to 0.03 / 0.15 ms. A likely
cause is that the opaque statement lines (UDC statements with skipped tokens and diagnostics) are real nodes now, so fewer paths
carry an error mark; this was not measured separately. The edits with a GC fell 140 → 91. The full parse of the corpus with the new parser is unchanged (3,313 → 3,320 ms) although it now parses every statement of
the construct list.

**W3 Ruling T8-3 (the net9 VO 10k number):** W3 recorded 3.35 → 4.72 ms with diagnostics on this document. The same parser
measured again today gives 0.765 ms (W3: 4.724 ms), and its diagnostics-only p95 on that document is unchanged (W3 0.226 ms, today
0.219 ms); the GC counts of the two runs are 13 and 12, the edits over 10 ms 45 (W3) and 35 (today). The W3 value does not
reproduce; what caused it is not shown by this evidence. After W4: 0.528 ms (diagnostics only p95 0.036 ms).

**Recorded, not analysed:** the net48 concat-vo document **without** diagnostics rose from 1.155 to 2.824 ms p95 (mean 1.21 →
1.51 ms, edits over 10 ms 24 → 31; W3 measured 1.693 on the W3 code), while the same document on net9 is unchanged (0.480 →
0.465 ms) and with diagnostics it fell (4.868 → 3.288 ms). A likely factor is that the VO bodies now build statement nodes where
they had opaque lines, but this was not measured; it stays far below 10 ms. In both runs `XsParserBaseline` reports one failed
file (`C431.prg`, NullReferenceException in XsParser, as in W1–W3), left out of both runs alike.

**Outcomes** (net48 keystroke runs, 2,000 edits): before and after IncrementalMember 1,654, IncrementalMemberRange 227,
Incremental 78, IncrementalRange 22, PreprocessorTrivia 18, NoContainingEntity 1 (identical; W4 adds no new reparse path for
the bench's edits).

## 11. Known gaps and deliberate deviations

- **One-word ends** (Ruling T2-1): ENDTRY / ENDSEQUENCE / ENDFOR / ENDWITH / ENDFUNC / ENDPROC follow the compiler's lexer
  (keywords only in FoxPro, ENDSEQUENCE in XBase++); in Core/VO a TRY closed by ENDTRY has a missing END, as for the compiler.
  XsParser accepts them everywhere (Q54).
- **Hard keywords as names** (Rulings T1-1, T3-2, T6-2): in Ide mode EXIT/LOOP/BREAK/THROW/REPEAT/PRIVATE/PUBLIC followed by a token
  that continues an expression are read as a name (ExpressionStatement); Compiler mode keeps ANTLR's error. `BREAK(x)` / `THROW(x)`
  are jump statements, `nop()` is the NOP statement (Ruling T1-2). CATCH/FINALLY/RECOVER are not read as names in Ide mode
  (`catch := 1` stays a UDC line in the IDE; Ruling F-3, W5).
- **Stray middle keywords** (final review Important 2, fixed in the fix wave): a CATCH, FINALLY, RECOVER or UNTIL line outside its
  statement (also a second FINALLY or a CATCH inside a FINALLY block) and an unknown `BEGIN xyz` line are an error in Compiler mode,
  as for ANTLR (the hard keywords start an expression statement with a missing name, UNTIL is the name `until`, so a bare `UNTIL`
  stays valid as for ANTLR); in Ide mode they stay UDC lines without a diagnostic.
- **SWITCH without sections** (final review Important 1, fixed in the fix wave): `SWITCH n` / `END SWITCH` gets a missing CASE
  section in front of its END line in both modes (two diagnostics at the END line, as REPEAT without UNTIL), as ANTLR reports an
  error (`(SwitchBlock+=switchBlock)+`).
- RECOVER USING declares no local (Ruling T2-2); a REPEAT without UNTIL reports two diagnostics at the same position (Ruling T2-3).
- **WITH** (Ruling T3-1): `WITH` + white space + `:`/`.` starts a WITH on an implicit member (C969); `with:Value` stays an expression;
  `with :x := 1` (blank before the colon) becomes a WITH with a missing END, a Compiler-mode C1 split (Ruling F-2, W5); `WITH (o)`
  with a blank is no WITH statement (Task 3 deferred minor, W5). The FoxPro class library after `WITH o AS T` is not parsed.
- **Implicit members** (Ruling T3-3): `:Name` / `.Name` are accepted anywhere a primary expression starts; `::Name` and `.&Name` stay
  W5 gaps.
- **SWITCH (n)**: a statement only when the next line starts with CASE/OTHERWISE; `switch(x)` as the last statement of a DO CASE clause
  followed by `CASE b` becomes a SWITCH that takes the DO CASE's clause (Task 3 deferred minor).
- **Declarations** (Task 4): `USING LOCAL x := 1` / `USING STATIC LOCAL x := 1` (not grammar) are no using declaration since the
  final fix wave (final review Important 3): LOCAL is taken only in front of IMPLIED, so the line is an expression statement on the
  name `using` with skipped tokens in Compiler mode (an error, as for ANTLR) and a UDC line in Ide mode; after VAR/IMPLIED the lexer
  makes IN an ID, so `FOREACH var IN c` is a syntax error (for the compiler too); `out:Value` /
  `ref.x` arguments parse as OUT/REF + ImplicitMember (Task 3 deferred minor). XsParser's line scope of the inline scan is not
  reproduced (Q58).
- **LOCAL FUNCTION** (Task 5): AWAIT expressions are not modelled yet (W5); `@@`-escaped member names in a local function's Namespace
  and XsParser climbing only two parents for a three-level nested local last entity are not reproduced (no corpus case); either END
  keyword closes either local kind (Ruling T5-2, Q63).
- **Memvars** (Task 6): XS9002 is the Compiler-mode memvar diagnostic (Ruling T6-3); MEMVAR/FIELD among type members carry no
  Compiler-mode diagnostic (Ruling T6-4); FoxPro gets the same memvar node (AS types, `M.` names not modelled; Ruling T6-5); a
  MEMVAR/PUBLIC line that is the last line of an END-less top-level FUNCTION is a statement with XS9002, while ANTLR ends the
  function and accepts a `filewidevar` (Ruling T6-6, next to W3 §10's STATIC-in-function gap); a mid-body memvar pragma (Ruling
  T6-7); Ide mode ignores pragmas (as XsParser); a Compiler-mode tree with memvar pragmas reparses fully. `private oTest as
  TestClass` gets XS1073 on AS in Ide mode too, FoxPro `PUBLIC x AS T` XS1073 (Task 6 deferred minor).
- **Initializers and block lambdas** (Task 7): object vs collection initializer is decided from the first member only
  (`Foo{}{ a := 1, 2 }`), and `CLASS{ a := 1 }` at statement start is an error for the new parser where ANTLR accepts it: both
  Compiler-mode C1 splits (Ruling F-2, W5; no corpus V line); `Do({ => …})` stays skipped (DO is a hard keyword); DEFINE values and
  parameter defaults with a multi-line block lambda are not cut at the first line by the adapter (Ruling T7-3); EXIT/LOOP inside a
  block lambda inside a loop attaches to the enclosing loop as XsParser's line scan would; an unclosed block lambda inside an
  attribute argument gets a generic diagnostic. A truncated codeblock head without its closing pipe (`{|a` / `{|` + EOS) no longer
  enters block mode (fixed in the final fix wave): it ends at the EOS with a missing `|` and `}`. The `'EXAMPLE'` rows are UDC lines
  (Ruling T7-2).
- **Task 8**: `PUBLIC GLOBAL USING x` / `STATIC GLOBAL USING …` are a skipped entity again (the guard restores the pre-W3 shape); a
  nameless VOSTRUCT is skipped entities while XsParser may build an empty-named entity (invalid input, no corpus effect).
- Not reproduced on purpose (R18): Q52, Q53, Q55–Q67 (§9.1; Q66 added in the final fix wave: the UDC/SET command lines open no
  block in the adapter, XsParser's command blocks that never close are its bug). Q54 is the one-word ends above. W3 §10 items are unchanged except the MEMVAR/FIELD lines in a VO
  class (W3 Ruling T5-1, replaced by D1) and the lone END of an opaque block in an accessor (closed by Task 3: the innermost block
  takes it).
- **Evidence paths**: `bench-before.json` / `bench-after.json` embed scratchpad paths with the user name (as the W1–W3 evidence
  does); they must be scrubbed before an upstream merge.

## 12. Concerns and open follow-ups

1. **Gate A residue** (§4.2): `if-contains` 177, `unattributed` 121, `cascade` 75, `if-region` 12 — W1/W2 classes, nothing new; 32
   of the cascade lines are Q67 consequences that stay `cascade` because the cascade rule runs first (Ruling T9-6, W5).
2. **Q53 by evidence** (Ruling T9-3): the cause rule checks the divergence of XsParser's two passes (old blocks pass has the Catch
   child, the locals pass no local) rather than the trigger; 4 of 22 lines (R708, `Workarea.prg` ×2, `SQLStatement.prg`) have a
   trigger that was not reproduced with XsParserBaseline. The catalogue wording is widened accordingly (§9.1).
3. **D1 in the FoxPro test files** (§8): `PUBLIC aValues(3,3)` in a class method is a class variable without memvars, so the method
   ends there, its END METHOD is stray (Q67) and three unsupported rows appear (FoxPro dimensions and memvars are out of SP2's
   scope). With the memvar option (FoxPro projects) these lines are statements.
4. **Harness known exceptions** 37 (Rulings T7-1 of W3, T9-4): none `gone`; the `gone` rule now fails the run, so a later wave that
   fixes one of them must remove it.
5. **Typed literal arrays** carry most of the remaining oracle disagreements (about 96 of 116 `'identifier' expected` files, the
   new `Memo.prg` V line; W3 Ruling T2-1): the largest W5 item for Gate C1.
6. **net48 VO document without diagnostics** (§10): the concat-vo per-document p95 rose 1.16 → 2.82 ms on net48 while net9 is
   unchanged and the with-diagnostics numbers fell; recorded, not analysed (far below the 10 ms limit). The W3 concern about the
   net9 VO 10k number (W3 Ruling T8-3) is resolved by measurement: it does not reproduce on the same parser (0.77 ms) and is 0.53 ms
   after W4.
7. Q58 and Q61 have no fixture entry (Q58 no fixture shape; Q61 pinned by unit tests); Q56, Q60, Q63 have no corpus line.

## 13. Rulings

Every `Ruling` line of the ledger (`.superpowers/sdd/2026-10-18-parser-phase1-sp2-w4/progress.md`), verbatim and in ledger order
(43 lines; T9-1 to T9-7 were added by the controller for Task 9, F-1 to F-3 after the final review, F-4 to F-6 after the fix wave); each states its cost if wrong. A status note follows where a later
task or this report changed or settled it.

**Pre-flight**

- **P1** — Ruling P1: node kinds are assigned sequentially per range in task order (statement range from 1116, declaration range from 1057, expression range from 1218), clauses/sections/VariableDeclaration in the statement range like ElseIfClause/CaseClause; the plan's per-task numbers are indicative only (T3 needs 13 statement-range kinds, so T4+ shift); each task's brief carries the next free number from the controller — the plan's ranges cannot hold T3's kinds, and kind values are not persisted anywhere (goldens dump kind names) — cost if wrong: renumbering kinds, no golden change. *Status: statements 1116–1144, expressions 1218–1225, no declaration kind (§9.2).*
- **P2** — Ruling P2: D1 is approved by the user with the plan, including the Ide-mode "no diagnostic" point; Task 6 implements it without stopping — the task text names it a ruling point only for disagreement, and none came — cost if wrong: one diagnostic switch in Ide mode. *Status: implemented in Task 6 (§8).*
- **P3** — Ruling P3: the git bundle backup (plan Task 9 Step 9) runs in the controller after the final whole-branch review and its fix wave, so the bundle contains the final state (W3 Ruling T8-1 precedent) — cost if wrong: none (a later bundle). *Status: open (after the final review).*
- **P4** — Ruling P4: implementers leave their changes uncommitted; the controller checks CRLF of changed .cs files and commits each task's working tree with the plan's message (plus the attribution line), then packages BASE..HEAD for review; fix rounds likewise (W3 Ruling P2) — cost if wrong: none (same commits, different hand).

**Task 1**

- **T1-1** — Ruling T1-1: in Ide mode EXIT/LOOP/BREAK/THROW followed by a token that continues an expression are read as a name (ExpressionStatement); Compiler mode keeps ANTLR's syntax error (these four are hard keywords in ANTLR) — Review Focus 2 wants expression statements in the IDE tree, the oracle needs ANTLR's verdict — cost if wrong: the IDE tree is more lenient than the compiler on four keyword-as-name forms. *Status: extended to REPEAT (Ruling T3-2) and PRIVATE/PUBLIC (Ruling T6-2).*
- **T1-2** — Ruling T1-2: `BREAK(x)` / `THROW(x)` are jump statements and `nop()` / `NOP()` is the NOP statement (ANTLR probe: jumpStmt/nopStmt precede expressionStmt); the brief's `SoftKeywords_StayExpressions` uses `nop(1)`, `nop := 1`, `nop:Foo()` instead of `nop()` — grammar authority over the plan's example — cost if wrong: one test sample.
- **T1-3** — Ruling T1-3: the Task 1 corpus delta (67 new M: cascade 31 in the LOCAL FUNCTION test files → Task 5; Q32 14, Q3/Q12 9, Q40 2, if-contains 2 known classes; unattributed 9: C654 default value, R897 INIT/EXIT PROCEDURE blockTokens (Q47 class), C985 FoxPro FOR/ENDFOR; V line Memo.prg typed array T2-1; harness 14 unconfirmed Q3/Q12 last-constructor matches with THROW bodies in ArrayBase/Binary/Currency/WinBool/WinDate) are diffs that opaque lines used to hide; they are triaged in Task 9 per plan Step 3 (route back to the owning task if a new-parser error) — cost if wrong: a fix round of Task 1 opened from Task 9. *Status: triaged in Task 9a, nothing routed back: the cascade lines are gone (Task 5); C654 is Q65, R897 Q47 (entry 96 and cause), C985 Q54; Memo.prg accepted; the 14 harness lines are Q11 known exceptions (Ruling T9-4).*

**Task 2**

- **T2-1** — Ruling T2-1: ENDTRY/ENDSEQUENCE (and ENDFOR) in Core/VO follow the compiler's lexer (identifiers there, ANTLR error), not XsParser's VS lexer that accepts them in every dialect; the XsParser behaviour gets quirk number Q54 (cause rule / acceptance of C968, C985 in Task 9); next free quirk Q55 — oracle C1 parity with the compiler outranks the IDE view for code the compiler rejects — cost if wrong: Core/VO files with ENDTRY show an unclosed TRY in the IDE until a lexer-level change. *Status: cause `xsparser:Q54`, 7 lines accepted (§6.2).*
- **T2-2** — Ruling T2-2: RECOVER USING e declares no local (goldens and XSharp.g4 recoverBlock: the name is a predeclared variable); the brief's "(USUAL)" local is dropped — R18 follows XsParser's output — cost if wrong: one local per RECOVER USING.
- **T2-3** — Ruling T2-3: a REPEAT without UNTIL keeps the brief's required Condition slot and reports two diagnostics at the same position — the brief fixes the node shape — cost if wrong: one diagnostic more than needed.
- **T2-4** — Ruling T2-4: the Task 2 corpus delta (VFP.Tests TRY blocks left open by XsParser's SET/locate command blocks, 35 + R915; Q52/Q53 locals; Entities lines revealed from opaque members; V lines C884/R873 memvar → Task 6) is triaged in Task 9 like Ruling T1-3 — cost if wrong: a fix round reopened from Task 9. *Status: the command blocks are Q66 (and `Set(`), the locals Q52/Q53; C884/R873 agree (error/error) since Task 6; accepted in Task 9a.*

**Task 3**

- **T3-1** — Ruling T3-1: `WITH` followed by white space and then `:`/`.` starts a WITH statement on an implicit member (C969 nested `WITH .Length`); without white space (`with:Value`) it stays an expression — a token-local stand-in for ANTLR's full-context prediction — cost if wrong: `with :x := 1` (blank before the colon) parses as a WITH with a missing END.
- **T3-2** — Ruling T3-2: `repeat(3)` follows Ruling T1-1 (REPEAT is a hard keyword like EXIT/LOOP/BREAK/THROW): in Ide mode it is read as a name when the next token continues an expression (ExpressionStatement), Compiler mode keeps ANTLR's error; the implementer's opaque-line reading goes into the fix round as a controller finding — Review Focus 2 lists `repeat(3)` as an expression statement and T1-1 is the precedent — cost if wrong: one more keyword-as-name form in the IDE tree. *Status: done in Task 3 fix round 1.*
- **T3-3** — Ruling T3-3: the implicit-member forms `::Name` and `.&Name` (XSharp.g4 880/885) stay W5 gaps (report deviation 4), and an implicit member is accepted anywhere a primary expression starts, as the grammar alternative has no WITH condition — W4's corpus rows need only `:Name`/`.Name` — cost if wrong: diagnostics on those two forms until W5. *Status: W5 hand-over (§16).*

**Task 4**

- **T4-1** — Ruling T4-1: ForStatementSyntax keeps one slot set for both forms (`Variable` / `AssignToken` / `InitialValue`, plus `LocalKeyword`/`VarKeyword`/`AsKeyword`/`Type` opt) instead of the brief's `Identifier`/`Initializer` names for the declaration form — the brief fixes the slot order ("follows the tokens") but two names for the same role would split every consumer; the names are indicative — cost if wrong: a mechanical rename.
- **T4-2** — Ruling T4-2: the Task 4 corpus delta (Q14(c) 80 Blocks ExtraInNew in 23 files from typed FOR LOCAL loops; Q57 2 locals in C948; 9 IS VAR locals fixed; harness: 3 Column.prg lines, a method end before `#include`) is triaged in Task 9 like Ruling T1-3 — cost if wrong: a fix round reopened from Task 9. *Status: causes `xsparser:Q14c` (89 lines) and `xsparser:Q57` (2); the Column.prg lines are Q11 known exceptions (Ruling T9-4).*
- **T4-3** — Ruling T4-3: the adapter's known line-scope divergence from XsParser gets quirk number Q58 (XsParser.prg ~3013: a line with OUT anywhere goes only through ParseForInlineLocals, so `LOCAL ok := TryParse(s, OUT VAR n)` declares only `n`; LOCAL/VAR/FOR lines are never scanned for IS designations); the W4 report lists it and Task 9 gives corpus lines of this shape the Q58 cause/acceptance; next free quirk Q59 — R18 requires a catalogue number for every XsParser deviation the adapter does not reproduce — cost if wrong: one catalogue entry renamed. *Status: listed (§9.1); no corpus line of its own (its OUT-line effect is a Q53 trigger).*

**Task 5**

- **T5-1** — Ruling T5-1: the Task 5 corpus delta (62 Q14(c) FOR LOCAL block lines, the Q48 STATIC nCounter lines, 8 Q62 namespace lines, ~34 Q59 locals lines, revealed by removing the cascade) is triaged in Task 9 like Ruling T1-3 — cost if wrong: a fix round reopened from Task 9. *Status: causes Q14c, Q48, Q62 (9 lines) and Q59 (69 lines); accepted in Task 9a.*
- **T5-2** — Ruling T5-2: the parser and adapter let `END FUNCTION` close a `LOCAL PROCEDURE` and vice versa (XSharp.g4 `END funcproctype`), while XsParser.prg:337-345 accepts only the matching kind and otherwise ends the local entity before the line and closes the enclosing FUNCTION/PROCEDURE with it: quirk Q63 (no corpus or fixture occurrence; the W4 report lists it); next free quirk Q64 — R18: the grammar decides, XsParser's narrower match is its bug — cost if wrong: one catalogue entry. *Status: listed (§9.1) as Q67's local-function case (Ruling T9-2).*

**Task 6**

- **T6-1** — Ruling T6-1: in Compiler mode the memvar decision honours `#pragma options("memvar", on|off|default)` per position as ANTLR's HasMemVars does (`Options.HasOption(CompilerOption.MemVars, context, PragmaOptions)`); Ide mode stays on the parse options, as XsParser evaluates no pragma (implementer verifies) — D1 says "follows the compiler's HasMemVars rule", and without the pragma C904 and C974 would be new "ANTLR ok, new error" V lines caused by a new-parser defect (Gate C1) — cost if wrong: a pragma table passed into the parser for two corpus files. Goes into fix round 1 as a controller finding. *Status: done in Task 6 fix rounds 1–2 (table per green token); C904 and C974 ok/ok (§7.2).*
- **T6-2** — Ruling T6-2: `private := 2` / `public:Foo()` follow Ruling T1-1 (hard keywords as names in Ide mode when the next token continues an expression; Compiler mode keeps ANTLR's error), not the implementer's opaque line — Review Focus 2/5 and the T1-1/T3-2 precedent — cost if wrong: one more keyword-as-name form. Goes into fix round 1 as a controller finding. *Status: done in Task 6 fix round 1.*
- **T6-3** — Ruling T6-3: XS9002 (ERR_ParserError) with a memvar-specific message is the Compiler-mode diagnostic without memvars (the plan asked for "any diagnostic, ERR_SyntaxError-style"; XS1003 reads "'x' expected") — cost if wrong: one diagnostic code.
- **T6-4** — Ruling T6-4: MEMVAR/FIELD lines among a type's members get no Compiler-mode diagnostic (ANTLR: an error inside a class with END CLASS; behind an END-less VO class a valid file-wide declaration); no corpus V line shows it; W5 hand-over — cost if wrong: a C1 disagreement on such a file. *Status: W5 hand-over (§16).*
- **T6-5** — Ruling T6-5: FoxPro gets the same memvar statement node (foxmemvardecl AS types and M. names not modelled; FoxPro is out of SP2's scope); field_lines.prg reshaped so it keeps a Q48 STATIC case — cost if wrong: FoxPro detail for a later sub-project.
- **T6-6** — Ruling T6-6: (reviewer Minor 1, plan-mandated by D1) without memvars a MEMVAR/PUBLIC line that is the last line of an END-less top-level FUNCTION/PROCEDURE is a statement with XS9002 for the new parser, while ANTLR ends the funcproc and accepts a filewidevar (no HasMemVars condition, XSharp.g4:589-591) — a possible C1 verdict split; no corpus V line shows it; recorded for the W5 hand-over next to W3 §10's STATIC-in-function gap — cost if wrong: a V line on such a file. *Status: W5 hand-over (§16).*
- **T6-7** — Ruling T6-7: a `#pragma options("memvar", …)` inside a body: ANTLR evaluates HasMemVars at the start of the enclosing context (statement block), not at the statement's first token, so a pragma between two statements of a body gives ANTLR an error where the new parser has none (oracle probe mid.prg); not in the corpus; recorded for the W5 hand-over instead of mimicking ANTLR's prediction context now — cost if wrong: a V line on a file with a mid-body memvar pragma. *Status: W5 hand-over (§16).*

**Task 7**

- **T7-1** — Ruling T7-1: the two Q64 corpus lines (DbcSupport.prg 355, 442, unattributed) get a Q64 cause rule or acceptance in Task 9 — cost if wrong: two unattributed lines. *Status: cause `xsparser:Q64`, accepted (§6.2).*
- **T7-2** — Ruling T7-2: the `'EXAMPLE'` rows (`#xtranslate WITH` UDC lines and `new Example()`) are not initializers; they move to the W5 UDC/long-tail list — the plan's row mixed them in by construct name — cost if wrong: two U rows carried to W5. *Status: W5 hand-over (§16), 14 / 4.*
- **T7-3** — Ruling T7-3: DEFINE values and parameter defaults containing a multi-line block lambda are not cut at the first line by the adapter; no golden or corpus row shows it; W5 hand-over — cost if wrong: an M line on such a DEFINE/default. *Status: W5 hand-over (§16).*

**Task 8**

- **T8-1** — Ruling T8-1: Task 8 Step 3's "harness exit 0" is met up to the 17 unconfirmed lines that W4 Tasks 1–7 revealed (14 Q3/Q12 last-constructor lines in XSharp.RT/Types/{ArrayBase,Binary,Currency,WinBool,WinDate}.prg, 3 Column.prg lines, old end at an `#endregion`/`#include` line); Task 9 triages them (formula, cause or known exception) and the gate run must exit 0 — Ruling T1-3 routed them there — cost if wrong: none (Task 9 runs the harness as a gate). *Status: known exceptions (Ruling T9-4); the gate run exits 0 (§5.3).*

**Task 9**

- **T9-1** — Ruling T9-1: Task 9 is dispatched in two parts — 9a (Steps 1–4: stress specials, self-check, corpus run with the oracle, triage of every new/changed M/A/V entry and unsupported+, cause rules / allowlist / harness known exceptions for the new quirks, `--update-baseline` with `--accept` per reviewed file, plain run, thread check, evidence files) and 9b (Steps 5–7: performance against b6f4780783, the W4 report, the pinned full suite); the controller commits 9a and 9b separately and Step 8's message goes on the 9b commit — one context cannot hold the triage and the report — cost if wrong: one more commit. *Status: 9a committed (`19d2fca8a8`, fix round `50b7c8feec`); this report is 9b.*
- **T9-2** — Ruling T9-2: the new quirks Q65 (parameter default runs past the closing paren / IN/OUT/REF), Q66 (UDC/SET command lines open XsParser blocks that never close) and Q67 (a stray END <member> pops every entity on XsParser's stack) are accepted with their evidence; Q67 stays its own number, with Q63 named as its local-function case — Q67 covers every member kind and has corpus lines, Q63 has none — next free quirk Q68 — cost if wrong: one catalogue entry merged later.
- **T9-3** — Ruling T9-3: Q53's cause rule recognises the quirk from the dumps (old blocks pass has the Catch child, the locals pass no local) and covers 4 lines whose trigger was not reproduced (R708, Workarea.prg ×2, SQLStatement.prg); the W4 report widens Q53's wording to "CATCH local lost in XsParser's locals pass (trigger: TRY first after ELSE/ELSEIF/FOREACH/an OUT line, and other line-consuming paths)" — cost if wrong: 4 lines attributed to a broader quirk than their mechanism. *Status: wording widened (§9.1).*
- **T9-4** — Ruling T9-4: the 17 harness lines of Ruling T8-1 are Q11 (old end at an `#endregion`/`#include` line) and become KNOWN_EXCEPTIONS (W3 Ruling T7-1 precedent), not a formula change — cost if wrong: a longer known list.
- **T9-5** — Ruling T9-5: Q47's `blockTokens[0].type` lines are allowlist entry 96 (old/new values), its `.start` lines keep the cause rule (an entry cannot express the 5-character shift) — cost if wrong: none.
- **T9-6** — Ruling T9-6: the 32 CopyToTests/CursorToXmlTests cascade lines are Q67 consequences but stay `cascade` (the cascade rule runs first); W5 re-attributes them when it reorders/tightens the cascade rule — cost if wrong: 32 lines in the Gate A residue until W5. *Status: W5 hand-over (§16).*
- **T9-7** — Ruling T9-7: the net48 concat-vo per-document p95 without diagnostics (1.16 → 2.82 ms; net9 unchanged, the with-diagnostics numbers fell) is recorded, not analysed in W4, and goes to the Gate 1 perf step — Gate 0's aggregate passes with a large margin, one before/after pair was measured — cost if wrong: a per-document regression found later. *Status: recorded (§10, §12); Gate 1 perf step (§16).*

**Final review**

- **F-1** — Ruling F-1: one fix wave covers Important 1–6 plus the deferred minors the final review triaged "fix now" (T2 Q54 citations and Q53 wording, T2 BlockBuilder REPEAT close, T3 ParseEndLine and ParserPropertyTests enum/string + Present, T4 FOR EACH claim, T4 USING LOCAL, T4 typed-local helper, T5 pins, T7 `{|a` guard and the PeekToken/RemoveAll doc comments, T9a Q64 old type + negative test, T9b report wording); every other deferred minor goes to the W5 hand-over with its triage line — the process allows exactly one fix wave and these are cheap and local — cost if wrong: some W5 items done later than possible. *Status: done in the final fix wave (§11, §14); the other deferred minors are in the W5 hand-over (§16).*
- **F-2** — Ruling F-2: the Compiler-mode C1 splits the final review found by probe that need more than a local fix — `CLASS{ a := 1 }` at statement start (ANTLR ok, new error), the initializer kind decided from the first member (`Foo{}{ a := 1, 2 }`), `with :x := 1` (Ruling T3-1) — are recorded in the W4 report §11/§16 for W5; none occurs in the corpus (no V line) — cost if wrong: V lines on such files until W5. *Status: recorded (§11, §16).*
- **F-3** — Ruling F-3: CATCH/FINALLY/RECOVER (hard keywords) are not read as names in Ide mode, unlike Ruling T1-1's keywords; W5 decides with the other keyword-as-name forms — they are owner keywords whose terminator role would conflict — cost if wrong: `catch := 1` stays a UDC line in the IDE. *Status: recorded (§11, §16).*
- **F-4** — Ruling F-4: a SWITCH without sections reports two diagnostics (missing CASE and missing value of the placeholder CaseSwitchSection), not one — the same shape as Ruling T2-3's REPEAT without UNTIL; the C1 verdict (any diagnostic) is what the gate needs — cost if wrong: one diagnostic more than needed.
- **F-5** — Ruling F-5: the Compiler-mode diagnostic for stray block keywords also makes an unknown `BEGIN xyz` line an error in Compiler mode (ANTLR has no such statement either: the same C1 split closed) — cost if wrong: none for valid code.
- **F-6** — Ruling F-6: on broken code the IDE tree changes: `USING LOCAL x := 1` is a UDC line in Ide mode and `{|a` + EOS no longer swallows the following lines; no corpus or golden line has either shape — cost if wrong: a different IDE view of two invalid shapes.

## 14. Deferred minors (triaged by the final review)

The `minor (deferred)` lines of the ledger, verbatim, by task, each with the final review's triage (`final-fix-findings.md`,
Ruling F-1): *fixed* in the final fix wave, *W5* (in the hand-over, §16) or *closed*.

**Task 1**

- `_keywordAsNameAt` side channel keyed on token index (works; optional explicit ParseNameStatement or reset after ParseExpressionStatement). *(W5.)*
- HardKeywordAsName_CompilerMode_ReportsErrors asserts only NotEmpty for `exit := 1`; no `loop:Foo()`/`throw := TRUE` in Compiler mode, no shape pin. *(W5.)*
- Ide-mode `exit()`/`loop()` call branch untested; Qout_IdeMode duplicates Qout_BothModes; no incremental test for a member with `exit := 1` / `? x`. *(W5.)*
- Task 9 triage — the 14 unconfirmed Q3/Q12 harness diffs (ArrayBase/Binary/Currency/WinBool/WinDate) are an old end at the `#endregion` line before END STRUCTURE/CLASS for the last member, not a THROW effect (reviewer check (b): entity end ignores statement kinds). *(Closed: Ruling T9-4.)*

**Task 2**

- Q54 not cited in code/tests (OneWordEnds test comment, ParseTry/ParseSequence summaries, BlockBuilder "Not reproduced" remark). *(Fixed.)*
- REPEAT-without-UNTIL two diagnostics (Ruling T2-3) not pinned by count/position. *(W5.)*
- Q53 reason text wording (ELSE path: ReadLine consumed the EOS; the EOS-skip path is FOREACH). *(Fixed: the fixture-allowlist reason names the ELSE, ELSEIF/CASE and FOREACH paths and is widened per Ruling T9-3.)*
- BlockBuilder REPEAT close repeats Close's _open.Remove + Child by hand. *(Fixed: one `Close(block, keyword)` path.)*

**Task 3**

- `out:Value` / `ref.x` arguments now parse as OUT/REF modifier + ImplicitMember (CanStartExpression gained COLON/DOT, used at Expressions.cs ParseArguments); `(INT):x` cast check untested — pin the shapes. *(W5.)*
- ParseEndLine (Statements.cs ~839) duplicates ParseEndClause's body (missing-END branch, keyword, optional token, EatEos) — share one helper. *(Fixed: ParseEndClause overloads share one body.)*
- `switch(x)` as the last statement of a DO CASE clause followed by `CASE b` becomes a SWITCH that takes the DO CASE's clause (IsSwitchStatementStart look-ahead); document or test. *(W5.)*
- `WITH (o)` (blank before paren) is not a WITH statement (white-space rule only for `:`/`.`). *(W5.)*
- ParserPropertyTests.cs:331 passes XsSyntaxKind.SwitchStatement where the other rows pass strings; LoneEndOfInnerBlock_InGetBody lacks the contrast row (lone END directly in GET ends the accessor); LocalBuilder.cs:255/:268 inline `RawKind != 0 && !IsMissing` instead of Present(...). *(Enum vs string and Present fixed; the contrast row W5.)*

**Task 4**

- BlockBuilder remarks claim XsParser opens no block for FOR EACH ("as FOR LOCAL: Q14") without fixture/golden evidence — add a FoxPro quirk case or drop the claim. *(Fixed: claim dropped.)*
- `USING LOCAL x := 1` / `USING STATIC LOCAL x := 1` (not grammar) accepted silently, also in Compiler mode — a Compiler-mode diagnostic would match ANTLR. *(Fixed: final review Important 3.)*
- no test pins `Foo(out)`, `Foo(out:Value)`, `Foo(ref:Value)` (currently OUT + ImplicitMember for the colon forms). *(W5.)*
- LocalBuilder typed-As local blocks repeated in AddFor/AddOutArgument/AddForeach/AddTypeCase — a TypedLocal helper. *(Fixed.)*

**Task 5**

- QuirkFixture_NewSide does not pin FUNCTION Make / LocalFunc Create of local_functions_q59_q62.prg while the Q59/Q60 entries cover the whole file without values. *(Fixed: final review Important 6.)*
- Q61 only unit-test pinned; a WHILE … LOCAL FUNCTION … LOOP/ENDDO case with a value-narrowed Blocks entry in the quirk fixture would add golden evidence. *(W5.)*
- nested-type scan's localFunctions count never resets at a member boundary (stray END FUNCTION after an END-less local function: scan and parse disagree; recovery-only) — document or reset. *(W5.)*
- EntityBuilder.AddLocalFunctions takes its owner as _entities[^1] (implicit coupling) — pass the entity. *(W5.)*
- "@@"-escaped member names and XsParser climbing only two parents for a three-level nested local last entity not recorded in code/remarks; no test for `LOCAL FUNCTION` text after a `;` continuation. *(W5.)*

**Task 6**

- ParseDiagnostics_PrunedWalk_FindsEveryMark does not cover the new IsUnexpected mark nor run in Compiler mode. *(W5.)*
- Edit_MemvarAndFieldLines and the D1 part of Edit_InMethodBeforeFieldLine never assert LastParseWasIncremental; no incremental test with MEMVAR/FIELD among VO class members. *(W5.)*
- PrivateWithAs pins no diagnostic counts; record for Task 9: `private oTest as TestClass` now XS1073 on AS in Ide mode too, FoxPro `PUBLIC x AS T` gets XS1073 (T6-5). *(Recorded: §11; the counts W5.)*
- CopySpan unnecessary (TokenRangeSpan per name); UnexpectedTokenText default branch unreachable (document). *(W5.)*
- XsTokenAdapter allocates the `sources` list on every lex (Ide mode, no-pragma files); allocate only when a memvar pragma exists. *(W5, perf step.)*

**Task 7**

- a truncated codeblock head `{|a` / `{|` + EOS (close pipe missing) enters block mode and absorbs following lines; guard with `openPipe.Kind == OR || !closePipe.IsMissing` and add the recovery sample. *(Fixed.)*
- while _unclosedBlockStop is set, PeekToken(1) skips the real token at the stop (document or shift); skipped-token lists mutated in place (consumed.RemoveAll). *(Fixed: documented.)*
- object vs collection initializer decided from the first member only (`Foo{}{ a = b, c }`). *(W5: Ruling F-2.)*
- no asserting test for an unclosed block lambda before a following FUNCTION; none for `CLASS{…}` at statement start; adapter tests Core only. *(W5.)*

**Task 8**

- AddModifierTokens now skips IsMissing modifiers (harmless); harness treats any `--` argument as an option; nameless VOSTRUCT: new parser skips it while XsParser may build an empty-named entity (no fixture). *(W5.)*

**Task 9a**

- Q64 rule does not require old typeName OBJECT; missing negative tests for Q52 (TO not on CATCH TO), Q55 (plain line), Q47 (token neither INIT nor EXIT), Q64 (no lambda); Q62 accepts any namespace prefix; Q53 does not check the local is the CATCH identifier. *(Q64 old type and its negative test fixed (final review Important 5: the dialect's missing type, OBJECT or USUAL); the other negative tests, the Q62 prefix and the Q53 identifier check W5.)*

**Task 9b**

- §1/§10 state the diagnostics-walk speed-up cause without a measurement (hedge); §10 "came from the edits that a GC hit" not shown by the evidence and "Ruling T8-3" should read "W3 Ruling T8-3"; §9.3 "No fixture or golden change in Task 8 or 9" contradicts the 3 Q47 reason edits (say no .prg or golden change); §11 "Not reproduced on purpose" list omits Q66; §3 Not-in-W4 `?` rows mix formats; §2 final-tn wall 298 s ran concurrently with the suite (footnote); bench JSONs embed scratchpad paths with the user name. *(Fixed in this report; the bench JSON paths stay, as in W1–W3, and are to be scrubbed before an upstream merge, §11.)*

**Final review** (minors, W5)

- Q66 `CommandBlockCause` ordering tightening. *(W5.)*
- CATCH/FINALLY/RECOVER as names in Ide mode (Ruling F-3). *(W5.)*

## 15. Test suite

`dotnet test Artifacts\bin\XSharpSyntax.Tests\Debug\net9.0\XSharp.Syntax.Tests.dll`, pinned to the P-cores
(`cmd /c "start "" /affinity FFFF /b /wait dotnet test …"`):

| State | Tests | Failed | Test time (VSTest) | Wall |
|---|---:|---:|---:|---:|
| W3 report (`9ab838c8af` + Task 8 tree) | 9,402 | 0 | 2 m 3 s | 127 s |
| W3 final (`b6f4780783`, after the final fix wave, not pinned) | 9,415 | 0 | 2 m 20 s | |
| **After W4** (`50b7c8feec`; test DLL built 03:30:20 from that tree) | **10,172** | **0** | **2 m 19 s** | 148 s |
| After the final fix wave (`1cf72a81df` + fix wave, not pinned) | 10,193 | 0 | 2 m 12 s | |

Counts per task (each task's final full run, from its report): Task 1 9,522; Task 2 9,616 (9,611 + fix round); Task 3 9,757;
Task 4 9,988; Task 5 10,101; Task 6 10,132 (10,126, fix rounds 10,130 / 10,132); Task 7 10,151; Task 8 10,163; Task 9a 10,172
(10,171 + the fix round's Q59 test). 9,415 → 10,172 is +757 tests (+8 %); the pinned time rose by 16 s (+13 %) against W3's
2 m 3 s. Nothing was skipped, so `Goldens_AreFresh` and `Dump_IsDeterministic` ran. The final fix wave adds 21 cases (SWITCH
without sections 3, stray middle keywords 8 + 3, USING LOCAL 3, codeblock head without closing pipe 3, the Q64 negative test 1)
and extends `Recovery_TruncatedInputs_Terminate` and `ParserLocalFunctionTests.QuirkFixture_NewSide` without new cases.

## 16. Hand-over to W5

Every open item: the W3 §14 W5 list carried forward (counts updated to final-tn), the plan's "Not in W4" rows with today's
counts, the W4 rulings that route to W5 and the open points of §11/§12, and the deferred minors the final review triaged W5 (§14).
The final review's three Compiler-mode C1 splits that had a local fix (a SWITCH without sections, stray CATCH/FINALLY/RECOVER/UNTIL
lines, `USING LOCAL x := 1`; Important 1–3) were fixed in the final fix wave and are not in this list.

**From W4 (rulings and open points)**

- Ruling T3-3: implicit-member forms `::Name` (XPP self access, also `'identifier' expected` `::Pos`) and `.&Name`.
- Ruling T6-4: a Compiler-mode diagnostic for MEMVAR/FIELD among a type's members (ANTLR: error inside a class with END CLASS,
  valid `filewidevar` behind an END-less VO class).
- Ruling T6-6: a MEMVAR/PUBLIC line as the last line of an END-less top-level FUNCTION/PROCEDURE without memvars (ANTLR ends the
  funcproc and accepts a `filewidevar`); together with W3 §10's STATIC-in-function gap (ANTLR reads a file-wide STATIC there).
- Ruling T6-7: a `#pragma options("memvar", …)` between two statements of a body (ANTLR evaluates at the start of the enclosing
  block).
- Ruling T7-2: the `'EXAMPLE'` rows, 14 / 4 (`#xtranslate WITH` UDC lines, `new Example()`), with the UDC decision.
- Ruling T7-3: DEFINE values and parameter defaults that contain a multi-line block lambda (the adapter does not cut them at the first
  line).
- Ruling T9-6: re-attribute the 32 CopyToTests/CursorToXmlTests `cascade` lines to Q67 when the cascade rule is reordered/tightened.
- AWAIT expressions (Task 5; the oracle's `AWAIT … {=>` file); the FoxPro class library after `WITH o AS T`.
- Ruling F-2, Compiler-mode C1 splits found by probe in the final review (no corpus V line): `CLASS{ a := 1 }` at statement start
  (ANTLR ok, new error); the initializer kind decided from the first member (`Foo{}{ a := 1, 2 }`); `with :x := 1` (Ruling T3-1,
  a WITH with a missing END for the new parser).
- Ruling F-3: CATCH/FINALLY/RECOVER as names in Ide mode (`catch := 1` is a UDC line in the IDE), decided with the other
  keyword-as-name forms (`_keywordAsNameAt`, Rulings T1-1, T3-2, T6-2).
- Cause-rule tightening (Task 9a deferred minor; the Q64 old missing type and its negative test were done in the final fix wave):
  negative tests for Q52/Q55/Q47 and for Q64 without a lambda, Q62 namespace prefix, Q53 CATCH identifier check; Q66
  `CommandBlockCause` ordering (final review).
- Deferred minors triaged W5 (§14): Task 1 `_keywordAsNameAt` side channel, Compiler-mode hard-keyword asserts (NotEmpty only),
  the `exit()` call branch / Qout duplicate / incremental test; Task 2 REPEAT-without-UNTIL diagnostics pinned by count and
  position; Task 3 `out:Value` / `ref.x` / `(INT):x` shapes, `switch(x)` look-ahead into a DO CASE, `WITH (o)`, the lone-END
  contrast row in `LoneEndOfInnerBlock_InGetBody`; Task 4 `Foo(out)` / `Foo(out:Value)` / `Foo(ref:Value)` pins; Task 5 Q61 golden
  evidence, the nested-type scan's count reset, `AddLocalFunctions`' implicit owner, `@@` names / three-level climb / `;`
  continuation; Task 6 pruned-walk test (IsUnexpected, Compiler mode), incremental memvar asserts, PrivateWithAs counts,
  CopySpan / unreachable default, the `sources` allocation (perf step); Task 7 tests for an unclosed block lambda before FUNCTION and
  `CLASS{…}`, adapter tests beyond Core; Task 8 AddModifierTokens skip, harness `--` arguments, nameless VOSTRUCT.

**The plan's "Not in W4" rows (final-tn)**

- UDC command lines: `SET` 100 / 10, `command (name followed by name/keyword/literal)` 77 / 24, `'SET' in LocalDeclarationStatement`
  8 / 1, the `'EXAMPLE'` rows above, and the XsParser side of them (Q66).
- Null-conditional `?:`: `unexpected '?' in PropertyDeclaration` 85 / 16, `ReturnStatement` 32 / 6, `LocalDeclarationStatement` 18 / 3,
  `ExpressionStatement` 3 / 2, `MethodDeclaration` 1 / 1; oracle unexpected `?` 24 files.
- `GLOBAL::` / XPP `::`: `':' in LocalDeclarationStatement` 33 / 5, `PropertyDeclaration` 24 / 3, `MethodDeclaration` 10 / 2,
  `FieldDeclaration` 3 / 1, `ReturnStatement` 2 / 1.
- FoxPro `m.var`: `'.' in LocalDeclarationStatement` 11 / 4 (out of SP2 scope, as `'IN' in ForStatement` 7 / 1, `'IN' in
  ForeachStatement` 2 / 1, `'AFILES' in ForStatement` 5 / 1, `entity: LOCAL` 10 / 1 and the D1 rows of §8).
- Casts and the `expr AS T` operator: `'AS' in ExpressionStatement` 5 / 1, `'U' in LocalDeclarationStatement` 14 / 1, double casts
  (`Usual.prg` `IIF`/`_DATEVALUE`, `StringFunctions.prg` `NEXPRESSION`, the oracle's 1-file rows); oracle `')' expected` 31.
- Single-token rows: `'NINT' in ReturnStatement` 16 / 1, `'ELEMENT' in LocalDeclarationStatement` 6 / 1 (the other plan rows are 0,
  §3).
- Tuple deconstruction `{a, b} := f()` (`R913.prg`, a V line ok/error).

**Carried from W3 §14 W5 (counts final-tn)**

- Diagnostics: missing accessor END / END PROPERTY / END EVENT, zero-accessor property, mismatched accessor END keyword (W2 Ruling
  F-1; `ParserPropertyTests.SingleLoneEnd_AfterAccessor_ClosesTheAccessorOnly` asserts no diagnostics and flips on purpose); a better
  message than "PLUS expected" for a missing operator token.
- C677 VO `[ParamArray]` string-form attribute lists (`attributes in ConstructorDeclaration` 7 / 1, `MethodDeclaration` 7 / 1, W2
  Ruling T6-9); `unexpected ':' in PropertyDeclaration` 24 / 3 (`global::`, W2 Ruling F-5); the `… in ClassDeclaration` rows (14
  rows, 36 diffs, unchanged); `entity: statement or expression at entity level` 26 / 12 (W3 17 / 9; it now also takes the former
  `entity: RETURN` 6 / 1 and the D1 VFP lines), `entity: unexpected token COLON` 4 / 2.
- `':' in MethodDeclaration` 10 / 2, `'METHOD' in AccessDeclaration` 5 / 2, the C461 rows (`'}' in DefineDeclaration` 2 / 1,
  `'?' in QoutStatement` 1 / 1).
- `entity: DEFINE CLASS` 9 / 7 (FoxPro); `unexpected ':' / 'A' in FieldDeclaration` 3 / 1 each (C514 `GLOBAL::`, R896 XPP `NEW VAR`;
  the `'{'` row is gone).
- Typed literal arrays `<T>{…}` (Ruling T2-1 of W3): about 96 of the 116 `'identifier' expected` oracle files, the `Memo.prg` V line,
  `String.prg` GLOBAL, the `oracle_gap` fixture (W3 Ruling T3-2); when they land, restore `<CHAR>{ ' ' }` in
  `ParserVoEntityTests.Global_Forms`; the `][` arraysub form for VOSTRUCT members and declarators (W3 Ruling T4-2).
- The other `'identifier' expected` forms: generic calls `OfType<T>()`, `(c)->`, `:&fld`, `obj.&prop`, `List<INT>[]{2}`, tuple
  `LOCAL {a, b, c}`.
- Lambdas: comma-separated bodies, REF/OUT/IN/PARAMS parameters (W2 Ruling T5-2), mixed typed/untyped parameters.
- `C431.prg` `GETSET` UDC property (1 / 1).
- Q16 `IsExpressionCutAtComparison`: require the cut inside an unclosed bracket; `ParseAttributeLists` overshoot fallback.
- Cause-rule tightening of W3: the Q14a USING form is not header-only; Q42/Q41/Q43 test gaps; entry 82 `\]$` vs `\z`; Q50 has no
  source check; the Q5 EOF form should also require the new end not before the start of the type's last old child entity.
- `IsDllNameAt` stricter than XsParser (no corpus effect); a `_DLL` target with a missing `:` has no golden.

**W3–W5, not assigned to one wave** (Gate A residue, §4.2): `if-contains` 177, `unattributed` 121, `cascade` 75 (32 of them Q67,
Ruling T9-6), `if-region` 12.

**Perf step** (only if the net48 incremental p95 approaches the 10 ms limit): `IsAtAccessorBodyEnd` up to three bracket-group
scans per statement; `HasTypeClauseOnLine` scans the logical line of every `PRIVATE`/`PUBLIC` statement in a type member body.

**Gate 1 perf step** (W3 Ruling T8-3, updated by §10; Ruling T9-7): the net9 VO 10k rise of W3 does not reproduce (0.77 ms on the W3 code,
0.53 ms after W4); start instead with the net48 concat-vo document without diagnostics (1.16 → 2.82 ms p95 in W4) and the
with-diagnostics p95's sensitivity to GC placement on a 1,000-edit document.

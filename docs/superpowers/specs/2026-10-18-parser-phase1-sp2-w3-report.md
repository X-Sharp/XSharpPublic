# Phase 1 SP2 W3 Report: VO Entities

| | |
|---|---|
| **Status** | Wave report of W3 (spec §5 row W3, §4.4), plan Task 8 |
| **Date** | 2026-10-18 |
| **Spec** | `2026-10-14-parser-phase1-sp2-grammar-gaps-design.md` (§2 gates, §4.2 adapter and quirk catalogue, §4.4 wave procedure) |
| **Plan** | `docs/superpowers/plans/2026-10-18-parser-phase1-sp2-w3.md` (plan commit `c8524baca2`, code base `44657d105c`) |
| **Basis** | W2 report `2026-10-18-parser-phase1-sp2-w2-report.md` (cited as W2); W1 report; report 1 / report 2 (R1, R2) for the quirk catalogue |
| **Branch** | `feature/parser-phase1-diff`. Measured state: `9ab838c8af` (Task 7 fix round 1) plus the Task 8 working tree (stress specials in `Stress.cs`, `baseline.tsv`; no parser, adapter or runner change in Task 8) |
| **Corpus** | Core/VO, 2,358 files (unchanged since R1; `git diff 44657d105c HEAD -- src/Runtime src/CompilerTests` is empty) |
| **Old side** | `Artifacts\Shared\Debug\XSharp.VSParser.dll` (2026-10-14 19:00:47) and `XSharp.CodeModel.dll` (19:00:50), as in W0–W2; not rebuilt |
| **Evidence** | `phase1-evidence/sp2-w3/`: `report.json.gz` and `report.md` of the final run (final-tn), `self-check.md`, `bench-before.json` / `bench-after.json` (§9), `define-files-parse.txt` (§9.1), `accepted-files.tsv` (every accepted file with its entries and reasons, §6), `when-entries-confirmed.txt` (output of the standing harness `XSharpSyntax.Diff/tools/when-entries-harness.py`, §5.3), `oracle-first-diagnostic.txt` (§7), `endcheck.py` (the new-side end-line check, §6.4) |

## 1. Result

**DEFINE, GLOBAL and file-wide STATIC variables, `_DLL FUNCTION/PROCEDURE`, VOSTRUCT and UNION with their members,
`_INIT1`–`_INIT3`/`INIT`/`EXIT` procedures and file-wide MEMVAR/FIELD/PUBLIC are real nodes now, and a type member's body
ends at a class-variable line. The corpus run with the oracle exits 0 against the updated baseline, with zero crashes.
Unsupported drops from 44,544 to 5,803; Mismatch rises from 2,400 to 2,782 (450 new lines, all attributed to an XsParser
quirk or an `#ifdef` shape, 68 fixed); the cause `member-kind` is retired and no new line is `cascade` or `unattributed`.**

| Run | Unsupported | Allowlisted | Mismatch | A lines | V lines | Crash | Exit |
|---|---:|---:|---:|---:|---:|---:|---:|
| Before W3 (W2 final, `44657d105c` baseline) | 44,544 | 60,790 | 2,400 | 6,602 | 912 | 0 | 0 |
| **After W3** (final-tn, new baseline) | **5,803** | **67,204** | **2,782** | **10,421** | **605** | **0** | **0** |
| Change | −38,741 | +6,414 | +382 | +3,819 | −307 | 0 | |

- **Construct list** (§3): every W3 row is at 0 except the "Not in W3" rows. What is left of the two modifier rows is the
  FoxPro memvar statements the plan put in W4 (`PRIVATE` 6 / 2, `PUBLIC` 9 / 2); `entity: DEFINE CLASS` (9 / 7) is the renamed
  FoxPro row (W5). `member-kind` is gone; the accepted `cascade` lines of `Win32.prg`, `C317.prg` and `TestDBF.prg` are fixed.
- **Accepted** (§6): 450 new `M` entries, 3,819 new `A` entries, 10 unsupported+ entries and 5 new `V` lines in 256 files,
  each file accepted alone with `--accept <file>` after review. No changed entry. **No new-side error was found** in the
  review (§6.4), so no file was held back.
- **Runner** (§5): Task 7's rules (Q41 tightened, Q19 bound, entry 82 narrowed, member-kind retired, causes Q42–Q44, Q46,
  Q48–Q51, Q5 EOF form, Q14a USING form), allowlist entries 89 (Q45) and 90–95 (Q3/Q12 for the last DEFINE/GLOBAL); the
  standing harness confirms every `when` entry (X 10,421, Y 10,401, the 20 known exceptions of Ruling T7-1, exit 0).
- **New quirks** (§8.1): Q43–Q51 (Q43–Q48 named in Tasks 2–6, Q49–Q51 in Task 7; Q48 provisional, Ruling T6-1; next free Q52).
- **Oracle** (§7): "ANTLR ok, new error" 897 → 585. The W3 first-diagnostic rows (DEFINE 133, VOSTRUCT 94 + UNION 1, GLOBAL
  80 + STATIC GLOBAL 1, _DLL 32 + C134's attribute line 1, `_INIT`/`INIT` 9, file-level MEMVAR/FIELD/PUBLIC 4, the `CONST`/`STATIC`
  field lines 4, `avalues[0]` 1) are all gone: 311 of those 360 files now agree with ANTLR, 49 fail at a later first diagnostic
  of W4/W5. 312 V lines fixed, 5 new ("ANTLR error, new ok", the W4 HasMemVars class, Rulings T2-4/T5-3/T8-2).
- **Cost** (§9): Gate 0 passes. net48 incremental p95 with diagnostics **3.33 ms** (limit 10; before W3 4.64), full parse
  net48 **3,247 ms** vs lex + XsParser 10,060 ms (before 3,262 / 10,729). The DEFINE-heavy VO SDK headers (`Win32Defines.prg`,
  `WinUser.prg`, `WinNT.prg`, `CommCtrl.prg`, `WinGDI.prg`, …) parse in the same time as before within the measurement spread
  (§9.1). The VO 10k document alone (reported only): net9 p95 with diagnostics 4.72 ms (before 3.35), while net48 concat-vo
  with diagnostics fell 6.33 → 3.98 ms (Ruling T8-3: recorded, not analysed).
- **Test suite** (§13): 9,402 tests green, 2 m 3 s pinned (W2: 9,260 tests in 2 m 15 s); 9,415 after the final fix wave.
- **Final review** (range `44657d105c..c6b2f74f7f`): verdict "with fixes", one Important finding (the Q48 cause rule had no
  mechanism check, Ruling F-1) and doc minors (Ruling F-2), all closed in one fix wave (§12); no parser, adapter or baseline
  behaviour changed, the corpus run is unchanged (Q48 33, exit 0).
- **Stress** (§2): `XSharp.Syntax.Bench --stress 100000 --seed 11` with the W3 specials: **0 mismatches**.
- **Concerns** (§11): the fifth V line `R864.prg` (same class as Rulings T2-4/T5-3, named by Ruling T8-2); Q48 stays
  provisional; Gate A residue (`cascade` 1,248, `unattributed` 195, `if-contains` 161, `if-region` 10); the reported-only net9
  VO 10k number rose (3.35 → 4.72 ms) while net48 concat-vo fell (6.33 → 3.98 ms), recorded and not analysed (Ruling T8-3);
  the before-W3 suite time in the scratch worktree is an environment effect.

## 2. Runs

Commands from the repository root, output in the session scratchpad, corpus runs pinned to the P-cores (`cmd /c "start "" /affinity
FFFF /b /wait <exe> <args>"` through a wrapper script; the exit code is the one in `report.md`). Build:
`msbuild src\XSharpSyntax.slnx -restore -p:Configuration=Debug -p:Platform=AnyCPU` (exit 0, no change in
`XSharpCodeAnalysis\Generated`) after the stress specials; Task 8 changes no runner code, so no rebuild between the runs.

| Run | Command | Unsupported | Allowlisted | Mismatch | Baseline result | Exit | Wall |
|---|---|---:|---:|---:|---|---:|---:|
| stress | `XSharp.Syntax.Bench --stress 100000 --seed 11` (Debug, W3 specials, unpinned): `stress: 100000 edits (6029 chains), seed 11, mismatches 0` | | | | **0 mismatches** | 0 | 347 s |
| self | `--self-check` | 0 | 0 | 0 | 0 differences | 0 | 199.2 s |
| w3 | (default, oracle on) | 5,803 | 67,204 | 2,782 | M new 450, changed 0, fixed 68; A new 3,819, changed 0, fixed 0; unsupported +10/−602; V new 5, changed 0, fixed 312 | 1 | 307.2 s |
| w3-update | `--update-baseline` | 5,803 | 67,204 | 2,782 | fixed entries, lowered counts and fixed V lines taken over | 1 | 264.9 s |
| acc-1…256 | `--files <f> --update-baseline --accept <f>`, one run per reviewed file (§6), unpinned | | | | each: new 0, changed 0, unsupported +0 after the update | 0 (all 256) | 1.0–3.1 s |
| **final-tn (evidence)** | (default, 16 threads) | 5,803 | 67,204 | 2,782 | all 0; A and V new/changed/fixed 0 | **0** | 269.1 s |
| final-t1 | `--threads 1` | 5,803 | 67,204 | 2,782 | all 0 | 0 | 326.4 s |

The w3 run's `diffs` and `oracle` arrays are byte-identical to those of Task 7's last run on the same code
(`jq -c '.diffs'` / `'.oracle'` MD5 `08eccdda…` / `9c073ff8…`), so the Task 7 counts (§4) are those of the migrated corpus.

**Thread check** (plan Step 4): `jq -c '.diffs, .oracle' report.json` of final-tn and final-t1 are identical (MD5
`60d2214858fe64f8e8f3f3ebc3a1901a` for both), and `diff -rq` of the two `new\` folders is empty. Both runs: crashes old 0,
new 0, comparer 0, oracle 0. The when-entry harness on final-tn exits 0 (§5.3).

`baseline.tsv` after W3: 17,566 lines (header, 2,358 `F`, 2,782 `M` (W2 2,400), 10,421 `A` (6,602), 1,399 `U` (1,982; counts sum to
5,803), 605 `V` (912)), UTF-8 without BOM, LF. `git diff --numstat`: 4,294 added, 983 removed.

## 3. Construct list

The plan's list (fresh run on `44657d105c`), diffs / files before and after (final-tn `unsupportedConstructs`):

| Construct | Task | Before | After | Result |
|---|---|---:|---:|---|
| entity: DEFINE | 2 | 28,621 / 215 | 0 | closed; the FoxPro `DEFINE CLASS` lines are named `entity: DEFINE CLASS` now (9 / 7, Not in W3) |
| entity: VOSTRUCT | 4 | 6,772 / 110 | 0 | closed |
| entity: _DLL | 3 | 2,490 / 74 | 0 | closed, including `C134.prg`'s `[DllImport(…)];` line in front of `_DLL` |
| entity: GLOBAL | 2 | 346 / 114 | 0 | closed (`STATIC GLOBAL`, `GLOBAL`, `INTERNAL GLOBAL`, `GLOBAL DIM`, `PUBLIC GLOBAL`, `GLOBAL CONST`, the GLOBAL in BEGIN NAMESPACE) |
| entity: UNION | 4 | 177 / 21 | 0 | closed |
| unexpected `_INIT3` / `_INIT1` / `INIT3` / `INIT2` in ProcedureDeclaration | 5 | 8 / 5 / 3 / 1 | 0 | closed |
| entity: modifiers + name (file-wide variable) | 6, 2 + 5 | 7 / 3 | 0 | closed: `R864`/`R873` function-body memvar lines are statements (Task 6), `R897`'s `static avalues[0]` a file-wide STATIC (Task 2) and its `init procedure` a procedure (Task 5) |
| PRIVATE (opaque statement) | 6 | 218 of 223 / 11 | 6 / 2 | the class-variable lines are closed; left: FoxPro memvar statements (`CursorToXmlTests.prg` 5, `TypeTests.prg` 1; Not in W3, W4) |
| INTERNAL / STATIC / CONST (opaque statement) | 6 | 39 / 16 / 1 | 0 / 0 / 0 | closed |
| PUBLIC (opaque statement) | 6 | 6 of 15 / 2 | 9 / 2 | `Win32.prg` `PUBLIC CONST` and `DBF.prg` `PUBLIC RLHitCount := 0 AS INT` closed; left: FoxPro memvar statements (`CopyToTests.prg` 8, `OtherTests.prg` 1; Not in W3, W4) |
| Oracle only: file-level `MEMVAR` (`C898`, `C908`), `FIELD` (`C901`), `PUBLIC gnew1` (`C688_2`); `CONST HeaderSize := 512 AS LONG` after a method (`DbtMemo.prg`, `Abstract.prg`) | 5, 6 | 6 + 2 files | 0 | all eight files are "ANTLR ok, new ok" |

**Not in W3** (now): `entity: DEFINE CLASS` 9 / 7 (W5; the plan counted 7 / 6 inside `entity: DEFINE`); FoxPro `PUBLIC`/`PRIVATE`
memvar statements (above; W4 with `HasMemVars`); `unexpected ':' / '{' / 'A' in FieldDeclaration` 3 / 1 each (`C514`
`GLOBAL::` initializer, `TestData.prg` `int[,]{2,2} {{…}}`, `R896` XPP `NEW VAR a`; W5); `entity: LOCAL` 25 / 3, `END FUNCTION`
43 / 5, `END PROCEDURE` 3 / 1, `END CLASS` 15 / 3 (W4); `FIELD` statements 33 / 6 (W4); `entity: RETURN` 6 / 1, `entity:
statement or expression at entity level` 17 / 9, `entity: unexpected token COLON` 4 / 2, `'INITCLASS'` 2 / 1 and the other
`… in ClassDeclaration` rows (14 rows, 36 diffs, unchanged; W5); `'KALIGNMENT'` 3 / 1, `'UGLOBAL'` 2 / 1 (W4/W5);
`_DLL METHOD/ACCESS/ASSIGN/CONSTRUCTOR/DESTRUCTOR` and `vodummyclauses`: no corpus occurrence. New and invalid: `unexpected
'}' in DefineDeclaration` 2 / 1 (`C461.prg` `DEFINE testdefine := }{1,2,3}`, crash-test code that degrades on its line; W5).

Unsupported in total: 44,544 → 5,803 (−38,741). Statement constructs that sat inside skipped entities or behind class-variable
lines are visible now (`unsupported+`, §6.3).

## 4. Mismatches by cause

### 4.1 Before and after

| Cause | Before W3 | After W3 | Fixed | New | Known re-attributed |
|---|---:|---:|---:|---:|---:|
| cascade | 1,331 | 1,248 | 61 | 0 | −22 |
| xsparser:Q3/Q12 | 477 | 477 | | | |
| xsparser:Q5 | – | 297 | | 294 | +3 |
| unattributed | 235 | 195 | 6 | 0 | −34 |
| if-contains | 138 | 161 | | 23 | |
| xsparser:Q44 | – | 55 | | 55 | |
| xsparser:Q32 | 49 | 49 | | | |
| xsparser:Q26 | 37 | 37 | | | |
| xsparser:Q49 | – | 36 | | 31 | +5 |
| xsparser:Q48 | – | 33 | | | +33 |
| xsparser:Q22 | 30 | 32 | | 2 | |
| xsparser:Q24 | 23 | 27 | | 4 | |
| xsparser:Q16 | 18 | 18 | | | |
| xsparser:Q39 | 4 | 14 | | 10 | |
| xsparser:Q23 | 12 | 12 | | | |
| if-region | 8 | 10 | 1 | 3 | |
| xsparser:Q14a | – | 9 | | 5 | +4 |
| xsparser:Q19 | 9 | 9 | | | |
| xsparser:Q27 | 8 | 8 | | | |
| xsparser:Q46 | – | 8 | | 8 | |
| xsparser:Q51 | – | 8 | | 2 | +6 |
| xsparser:Q50 | – | 7 | | 2 | +5 |
| xsparser:Q38 | 6 | 6 | | | |
| xsparser:Q42 | – | 6 | | 6 | |
| xsparser:Q40 | 6 | 6 | | | |
| xsparser:Q28 | 5 | 5 | | | |
| xsparser:Q13 | – | 4 | | 4 | |
| xsparser:Q41 | 4 | 4 | | | |
| xsparser:Q43 | – | 1 | | 1 | |
| member-kind | 0 | **retired** | | | |
| **Total** | **2,400** | **2,782** | **68** | **450** | 0 |

Joined on the identity (path, area, rule, key, field, by occurrence) against W2's `report.json` (`sp2-w2/report.json.gz`).
Transitions of known entries: cascade → Q48 22 (the span ends and END tokens of the methods in front of the Q48 fields in
`CopyToTests.prg`, `CursorToXmlTests.prg`, `OtherTests.prg`, `C904`, `CSmtp`), unattributed → Q48 11, unattributed → Q51 6
(`ACE.prg` fields), unattributed → Q49 5 (C493 `LB_IS` class), unattributed → Q50 5 (`R737`, `CdxLeafPage.prg` locals),
unattributed → Q14a 4 (`R922.prg` `Start` before a USING: its span and one local), unattributed → Q5 3 (`R737.prg` END-less
class `Foo` as the last type, the EOF form).

The 68 **fixed** entries are all gone (none frozen): the method/constructor ends that ran over class-variable lines (`cascade`
61: `Win32.prg` `OutputDebugString`, `C317.prg` and `ACE.prg`/`CdxHelpers.prg`/`DbtMemo.prg`/`FormSet.prg`/`TableInfo.prg`
constructors, `TestDBF.prg` `CheckDbfInBuffer`, `TestDbfNtx.prg`, `DbcSupport.prg`, `SQLHelpers.prg`, `CdxOrderBag.prg`,
`CdxTag.prg`, `DbfColumn.prg`, `OOP.prg`, `DataWindow.prg`, `CursorAdapter.prg`, `Page.prg`, `SQLFunctions.prg`, `Abstract.prg`,
3 each (Task 6), and `R876` `Start.prg` `TEST_STRUCT|Field|y` 1, Task 4), the entities those bodies swallowed (`unattributed`
6: the fields `Win32.prg` `CSTR_GREATER_THAN`, `CdxOrderBag.prg` `randInc`, `DataWindow.prg`, `TableInfo.prg` and the methods
`DataWindow.prg`, `OOP.prg` behind them) and `FlexArea.prg` `DELETED_DATA` (`if-region` 1).

### 4.2 What is left (the push-gate view)

Gate A (spec §2.1) wants only `xsparser:*` causes. After W3, 1,168 of 2,782 `M` lines carry one (W2: 688 of 2,400); the
others:

- **cascade 1,248**: the W2 classes, unchanged in kind: LOCAL FUNCTION/PROCEDURE files (`DbfCdxTests.prg`, `DbfTests.prg`,
  `ArrayTests.prg`, VO `MiscTests.prg`; W4), the FoxPro memvar files without the 22 lines now Q48, C461 Q29 nesting, the W1
  classes (end running over an unsupported successor).
- **unattributed 195**: all `known` (W1/R2/W2 residue: local-level shapes, `SET` blocks, string escaping in local expressions,
  `C667`, `C431`, one-line class ends, `C556` FIXED); 2 of them (`DbfCdxTests.prg`/`DbfTests.prg` `nCounter`) are Q48-shaped but
  their class is lost in the LOCAL FUNCTION cascade (W4). **No unattributed line is new.**
- **if-contains 161, if-region 10**: Q20/Q21 shapes of W0; the 26 new ones are VO entities ending before an `#ifdef` region
  (§6.2).
- **member-kind 0 (retired), attributes 0, enum 0.**

## 5. Runner changes

Task 8 changes no runner code. The runner changes of the wave are Task 7's (commits `9603174bc8`, `9ab838c8af`; README
"Confirmation harness" and cause list updated there):

### 5.1 Retired, tightened and widened rules

- `member-kind` retired (Ruling P3: a `--no-oracle` run on the Task 6 head had 0 member-kind lines; VOSTRUCT/UNION members are
  parsed since Task 4).
- Q41 tightened (W2 Ruling F-3): same number of `|` segments, parent segments equal ignoring case but not ordinally, every other
  segment ordinally equal, and the old parent type `isPartial`.
- Q19 continuation form bounded (W2 §14): the new end must lie above the next entity's XML doc block (`startOfXmlComments`).
- Q5 widened by the cause-only predicate `oldLastTypeToEof` (the last type of XsParser's types loop without END block token,
  old end at or after the last non-blank character); Q14a by an entity followed by a USING; Q39 by the calling convention.

### 5.2 New causes (`CauseAttributor.cs`)

| Cause | Rule (Task 7 report §1 and fix round 1) |
|---|---|
| Q42 | Blocks Value diff of a GET/SET/ADD/REMOVE/INIT block: `children[i]` none → `End`, or `closed` false → true with a lone END as last child |
| Q43 | VOGlobal `modifiers` whose New is Old plus `Const`, source line `GLOBAL CONST` |
| Q44 | VODLL `sourceCode` whose New is Old + `.` + a name or number (an allowlist entry cannot express "new = old + suffix", Ruling T7-3) |
| Q46 | VOStruct/Union `namespace` with empty Old, previous old entity outside a type a VOStruct/Union, New names an old Namespace containing it |
| Q48 | an old Field MissingInNew that starts inside a new member of the same parent and whose source line is `STATIC`/`PRIVATE`/`PUBLIC` + name (no AS/IS type clause for PRIVATE/PUBLIC; final review, Ruling F-1); the span end / END tokens of the entity in front of it; its Locals ExtraInNew |
| Q49 | the old entity's last parameter k untyped, new parameter k the same name with another type, the source has `name IS` |
| Q50 | Entities `value` / Locals `expression` whose New is Old + ` IS name`; the entity's typeName and the local's other values adopt it |
| Q51 | `span.endColumn` with equal stop and endLine, Old > New and Old beyond the old end line including its line break |

### 5.3 Allowlist entries: matches X, confirmed Y

Entry 82 narrowed in place (`old` `^(\s|//|/\*|#)[\s\S]*\]$`, `new` `^\[[\s\S]*\]$`, `when` kept); entry 89 appended (Q45,
VOStruct `interfaces`, old and new empty, no `when`: 617 diffs); entries 90–95 appended (Q3/Q12: VODefine and VOGlobal
`span.stop` / `endLine` / `endColumn`, `when` `oldIsLastEntity`, Ruling T7-2). `oracle-allowlist.json` stays empty.

The standing harness (`python -I -B src\Compiler\src\Compiler\XSharpSyntax.Diff\tools\when-entries-harness.py <run> <repo>`,
output `when-entries-confirmed.txt`) on final-tn: **exit 0**, `total X 10421  Y 10401  (known exceptions 20, not confirmed 0)`:
X = Y for every `when` entry except the 20 known exceptions of Ruling T7-1 (all still produced, none `gone`, none new). The
entries touched by W3:

| Entries | Quirk | Area, kind, field | `when` | X (all matches; of them VO entities) | Y |
|---|---|---|---|---:|---:|
| 90, 91, 92 | Q3/Q12 | VODefine `span.stop` / `endLine` / `endColumn` | `oldIsLastEntity` | 125 / 138 / 138 (new entries) | all |
| 93, 94, 95 | Q3/Q12 | VOGlobal `span.stop` / `endLine` / `endColumn` | `oldIsLastEntity` | 5 / 7 / 7 (new entries) | all |
| 74, 75, 76 | Q5 | one-line types before the next type | `oldEndsBeforeNextType` | 902 / 898 / 1,016 (VOStruct 842 / 842 / 880, Union 19 each) | all |
| 77, 78 | Q19 | entity before a documented entity | `lineEndBeforeNextXmlDoc` | 510 / 510 (VODefine 338, VOGlobal 1 each) | all |
| 82 | Q34 | `customAttributes` (narrowed) | `oldCustomAttributesWithTrivia` | 1,298 (W2 1,290; VODLL 1) | all |

Allowlisted 60,790 → 67,204 (+6,414): frozen `A` +3,819 (§6.1), entry 89 (Q45) +617, entries 30/31 (Q19/Q14(a) delta −2, no
`when`) +986/+985 (VODefine 1,874, VOGlobal 46, Field 40, VODLL 11: entities ending at their last token before a documented
entity), entry 7 (Q1) +7.

## 6. Accepted entries

Every new entry of w3 was reviewed against the source (classes below; a script check of the new end lines in §6.4); each of
the 256 files was then accepted alone. The per-file list with its entries and reasons is
`phase1-evidence/sp2-w3/accepted-files.tsv`.

### 6.1 Frozen `A` lines (3,819 new, 0 changed)

| Class | Entries | Reason |
|---|---:|---|
| Q5 (74–76) | 2,624 | END-less VOSTRUCT (2,564 lines) / UNION (57) extended by XsParser's types loop to the line before the next type; one single-line delegate (VFP `Enums.prg` `VFPErrorMessage`, 3 lines) whose successor is a DEFINE that is now an entity |
| Q19 (77, 78) | 680 | DEFINEs (676), 2 GLOBALs, 2 fields followed by a documented entity end at their last token |
| Q3/Q12 (90–95) | 420 | the last DEFINE (401) / GLOBAL (19) of a file extended to EOF (Ruling T7-2) |
| Q3/Q12 (45, 50, 55) | 60 | the last MEMBER of a file's last VOSTRUCT (Field; `C078`, `C221`, `C424`, `R795`, `ResourceDialog.prg`, `Structures.prg`, …) and two class fields that are now parsed (`FlexArea.prg` `DELETED_DATA`, `Win32.prg` `CSTR_GREATER_THAN`) extended to EOF |
| Q4 (58–60) | 14 | the last field of a type followed by another entity (`DataWindow`, `SqlDbTableInfo`, `TEST_STRUCT`, `CQMQUERYFILE`, …) |
| Q34 (82) | 8 | class `customAttributes` with leading trivia, newly compared because the classes' class-variable lines parse now (7: `C317` `Resources`, `CdxOrderBag`, `DBF`, `DatabasePropertyCollection`, `Workarea`, `SqlDbConnection`, `SqlDbTableInfo`); `C134.prg`'s `[DllImport]` on the VODLL `SetForegroundWindow` |
| Q26 (69–73) | 5 | `MacroCompiler.Example/Helpers.prg` namespace `MacroCompilerTest` popped at its GLOBAL |
| Q14(a) (41, 42) | 5 | a single-line DEFINE / GLOBAL / _DLL before a pseudo entity |
| Q13 (61–63) | 3 | `CdxOrderBag` `randInc`, the first of several field declarators |

### 6.2 New `M` lines (450 new, 0 changed)

| Class | Entries | Reason |
|---|---:|---|
| xsparser:Q5 | 294 | END-less VOSTRUCT (81 entities) / UNION (19) that is the last type of its file: XsParser extends it to EOF (`oldLastTypeToEof`); the new end is its last MEMBER line (checked, §6.4). 6 of them differ only in endLine/endColumn (old: column 0 of the line after the last member) |
| xsparser:Q44 | 55 | VODLL `sourceCode`: the adapter ends at the entry point or ordinal, XsParser after the DLL name and one `.name` (Ruling T3-4) |
| xsparser:Q49 | 31 | `_DLL` parameters declared with IS (`pt IS _winPOINT`): XsParser's parameter loop stops, typeName USUAL, calling convention and later parameters lost (C370, C493, COM, WinSock, WinUser) |
| if-contains / if-region | 23 / 3 | VODLLs (`GetThreadSelectorEntry`, `LoadLibrary`, `bind`, `FormatMessage`), GLOBALs (`WCFunc.prg`), `DbfCdx.prg` `MISSING_RECNO`, the WinNT `_winRTL_CRITICAL_SECTION` struct and `FlexArea.prg` `INDEX_NODE_PAD` in front of or around `#ifdef` regions: XsParser's end runs over the region (Q20/Q21), the new end is the entity's own line end (the struct: its last MEMBER) |
| xsparser:Q39 | 10 | varargs `...` in `wsprintf` (C545, WinUser): XsParser loses the rest of the header |
| xsparser:Q46 | 8 | `XSharp.VO/Functions/unsafe.prg`: VOSTRUCTs behind an END-less one inside BEGIN NAMESPACE have no namespace in XsParser |
| xsparser:Q42 | 6 | `C184.prg`, `C185.prg`: lone END of a GET accessor is the block's END child now (Ruling T1-1) |
| xsparser:Q14a | 5 | DEFINEs followed by USING (`R784`, `Registry.prg`, `ShellWindow.prg`) keep XsParser's header range; the new end is the EOS line end |
| xsparser:Q13 | 4 | `R793.prg` `GLOBAL ga, gb` |
| xsparser:Q24 | 4 | `C317.prg` `PRIVATE STATIC resourceMan AS GLOBAL::System…` fields (now parsed, Task 6): XsParser cuts the type at GLOBAL |
| xsparser:Q22 / Q50 / Q51 | 2 / 2 / 2 | `OOP.prg` `ConcurrentDictionary<…>>` field type; `R737.prg` `GLOBAL dw2 := 512 IS DWORD`; `WinSock.prg` `AF_NETDES`, `ACEStructures.prg` `ADS_MAX_KEY_LENGTH` behind a multi-line comment |
| xsparser:Q43 | 1 | `C150.prg` `GLOBAL CONST ggg` |

No new `cascade` or `unattributed` line.

### 6.3 Unsupported+ (10 entries, 13 counts, in 10 files) and V (5 new)

- `entity: DEFINE CLASS` +9 in 7 files (`C771`, `C922`, `C928`, `C929`, `R709`, `R935`, VFP `OOPTests.prg`): renamed from
  `entity: DEFINE` (the old construct's counts went down), Not in W3 (W5).
- `unexpected '}' in DefineDeclaration` +2 (`C461.prg`, invalid crash-test DEFINE, W5).
- `QMARK` 3 → 4 (`R897.prg`): the Q47 BlockTokens diffs of the now-parsed `init/exit procedure`s are classified Unsupported by
  their `?` statements (W4).
- `THROW` 0 → 1 (`XSharp.RT/Types/MemVar.prg`): the class `MemVar`'s `customAttributes` diff was attributed to its `STATIC`
  class-variable lines (`STATIC` 4 → 0); those parse now (Task 6), so the next unsupported construct of the class names it.
- **V new 5** ("ANTLR error, new ok"): `C673`, `C688`, `C914`, `R721`, `R864`. ANTLR's first error is a body-level
  `PRIVATE`/`PUBLIC` memvar statement (memvars off in the oracle's options; `R864` line 8 `public MyPublic as string`, a FoxPro
  test whose function body now keeps the line as a statement, Task 6); the new side had an error only because of a skipped
  file-level entity or the body boundary. Accepted with the reason of Rulings T2-4/T5-3 (W4 HasMemVars); `R864` is the fifth
  file of that class (Ruling T8-2).

### 6.4 Review and new-side check

Every class above was checked against the source (samples per class, all lines of the small classes). In addition a script
(`phase1-evidence/sp2-w3/endcheck.py`, `python -I endcheck.py <report.json> <repo-root>`, run on the w3 run) checked the **new** end line of every new `span.endLine` diff (A and M) of a VO entity: 924 VOStruct,
38 Union, 22 Field entries (16 MEMBER fields, 6 class fields), 139 VODefine, 9 VOGlobal, 4 VODLL (1,136; the script's "checked"
count includes the 6 class Field entries, which it passes without an end rule and which were looked at by hand): a struct ends on a MEMBER or END line, a member on its own line, a DEFINE/GLOBAL/_DLL on its own logical line (its
start line and its `;` continuations): **0 failures**. No line was found where the new parser or the adapter is wrong, so
every file was accepted. The Task 6 deferred minor "a single-modifier line like `NEW Foo{}` inside a type method now ends the
body" shows no corpus effect (no new `cascade`/`unattributed` line), and Ruling T2-3 (END-less VO class kept open by XsParser
across DEFINE/GLOBAL) produced no new line either.

## 7. Oracle start set

final-tn, 2,358 files:

| ANTLR | New parser | Files (W2) |
|---|---|---:|
| ok | ok | 1,641 (1,329) |
| ok | error | 585 (897) |
| error | ok | 20 (15) |
| error | error | 112 (117) |

Disagreements 605 = `V` lines; allowlisted 0. First-error ordinals of the 112 error/error files: equal 65, different 47
(W2 65 / 52).

### 7.1 By the new parser's first diagnostic (585 "ANTLR ok, new error")

From `report.json` `newFirstDiagnostic`, grouped as in W2 (entity keyword behind modifiers for XS9002, first word of the token
for XS1073, message for XS1003); full list in `oracle-first-diagnostic.txt`:

| First diagnostic | Files (W2) | Wave |
|---|---:|---|
| XS1003 `'identifier' expected` | 329 (306) | W4/W5 |
| XS1073 unexpected `VAR` | 130 (116) | W4 |
| XS1003 `')' expected` | 53 (48) | W5 |
| XS1003 `'TO' expected` | 17 (15) | W4 |
| XS1073 unexpected `{` | 17 (16) | W4/W5 |
| XS1073 unexpected `?` | 11 (11) | W5 |
| the rest, 1–2 files each (`'}' expected`, `:`, `KFIELDINFOTYPE`, `EXPORT`, `IIF`, `KWHERE`, `NMODE`, …) | 28 | W4/W5 |
| XS9002 (any entity) | **0** (W2 W3 rows: DEFINE 133, VOSTRUCT 94, GLOBAL 80, _DLL 32, MEMVAR 2, UNION, STATIC GLOBAL, FIELD, `gnew1`, `avalues[0]`, the C134 attribute line 1 each) | |
| XS1073 `_INIT3` / `_INIT1` / `INIT3` / `INIT2` / `CONST` / `STATIC` | **0** (4 / 2 / 2 / 1 / 2 / 2) | |
| **Total** | **585** (897) | |

Mapping to the plan's oracle rows (plan "Construct list", Task 8 Step 3: DEFINE 133, VOSTRUCT/UNION 95, GLOBAL 82, _DLL 33,
INIT 9, file-wide 4, CONST 2 = 358 files): DEFINE 133 = XS9002 DEFINE 133; VOSTRUCT/UNION 95 = VOSTRUCT 94 + UNION 1; GLOBAL 82
= XS9002 GLOBAL 80 + `STATIC GLOBAL` 1 (`C583`, grouped `STATICGLOBAL`) + `static avalues[0]` 1 (`R897`, grouped `AVALUES[0]`);
_DLL 33 = XS9002 _DLL 32 + the `C134.prg` attribute line 1; INIT 9 = XS1073 `_INIT3` 4 + `_INIT1` 2 + `INIT3` 2 + `INIT2` 1;
file-wide 4 = XS9002 MEMVAR 2 + FIELD 1 + `gnew1` 1; CONST 2 = XS1073 `CONST` 2 (`DbtMemo.prg`, SQLRdd `Abstract.prg`). The
report's set adds XS1073 `STATIC` 2 (`CdxHelpers.prg`, `TableInfo.prg`: `STATIC PRIVATE` class-variable lines, Task 6), which the
plan's oracle row list did not name: 358 + 2 = 360.

Of the 360 files whose W2 first diagnostic was a W3 row, 311 agree with ANTLR now and 49 fail at a later first diagnostic of
W4/W5 (`'identifier' expected` 25, `VAR` 14, `')' expected` 5, `'TO' expected` 2, `KWHERE`, `NMODE`, `{` 1 each); that, and
files that reach further now, is why the W4/W5 rows grew.

### 7.2 "ANTLR error, new ok" (20)

W2's 15 (W0's 14 memvar files plus `R868.prg`) and the 5 new files of §6.3; all are body-level memvar statements that ANTLR
rejects with memvars off (oracle options and `HasMemVars` in W4).

## 8. Quirks, node shapes, goldens and fixtures

### 8.1 New quirks (catalogue R1 appendix B, R2 §8, W0 §4.1, W1 §8.1, W2 §8.1)

| Quirk | Description | Source | Evidence | Decision |
|---|---|---|---|---|
| **Q42** (W2) | lone END of a property/accessor not taken as END line | XsParser.IsEndOfEntity | W2 §8.1; W3 corpus `C184.prg`, `C185.prg` (6 `M`) | the adapter stops reproducing it (Task 1, Ruling T1-1); 6 fixture entries (`properties.prg`, `events_operators.prg`); cause `xsparser:Q42` |
| **Q43** | GLOBAL CONST: `Const` only on the 2nd+ declarators (`GLOBAL CONST c` and the first of `c1, c2` have none) | `ParseVOGlobals` (Const set inside the COMMA loop) | golden `vo_defines_globals`; corpus `C150.prg` (1 `M`) | not reproduced; fixture entry; cause `xsparser:Q43` (with a `GLOBAL CONST` source check) |
| **Q44** | VODLL SourceCode ends after the DLL name and one `.name` (`my.dll.Entry` → `my.dll`, `KERNEL32.123` → `KERNEL32`) | `ParseVODLL` | golden `vo_dll` (3 entries); corpus 55 `M` | not reproduced (Ruling T3-4); cause `xsparser:Q44` (Ruling T7-3) |
| **Q45** | a VOSTRUCT without ALIGN gets `interfaces [""]` (inverted `IsNullOrEmpty(sAlign)` test) | `ParseVoStruct` | goldens `vo_structs`, `vo_entities`, `locals`; corpus 617 diffs | not reproduced; allowlist entry 89 (old and new empty) |
| **Q46** | a VOSTRUCT/UNION directly behind an END-less one inside a namespace gets no parent and no namespace (`AddAsChild` while the previous struct is still on the entity stack) | `ParseVoStruct` / `ParseVOUnion` | golden `vo_structs`; corpus `unsafe.prg` (8 `M`) | not reproduced; cause `xsparser:Q46` |
| **Q47** | `INIT`/`EXIT procedure`: XsParser puts the INIT/EXIT token instead of PROCEDURE into BlockTokens | `ParseFuncProc` (`_modifiers:Add(SELF:Lt1)` while Lt1 is INIT) | golden `vo_init_filewide` (4 entries); corpus `R897.prg` (4 diffs, Unsupported by its `?` statements) | not reproduced (Task 5 concern 4) |
| **Q48** (provisional) | inside a member of a type every `modifiers name` line is a Field (memvars off), so `STATIC z := 1`, `PRIVATE x := 1`, `PUBLIC y` in a method become fields and the method ends on its header | `IsStartOfEntity` | golden `field_lines` (5 entries, 2 expected-unsupported pins); corpus 33 `M` (re-attributed from cascade 22 / unattributed 11) | not reproduced (plan Review Focus 3); cause `xsparser:Q48`; W4 decides with HasMemVars (Ruling T6-1) |
| **Q49** | the parameter loop reads AS/IN/OUT/REF/PARAMS but not IS: `pt IS _winPOINT` gets USUAL and ends the list | `ParseParameterList` (XsParser.prg:2512–2560) | corpus 36 `M` (31 new VODLL, 5 known, C493 `LB_IS`) | cause `xsparser:Q49` |
| **Q50** | an initializer expression stops at IS (`GLOBAL dw2 := 512 IS DWORD`, `LOCAL x := SELF IS CdxTagList`); the new side parses the type check as the compiler does | XsParser `ParseExpression` | corpus 7 `M` (`R737`, `CdxLeafPage.prg`) | cause `xsparser:Q50` |
| **Q51** | EndColumn = end token Column + Text.Length is no column of the end line when the end token is a multi-line `/* */` comment | `TextRange.WithEnd` (TextRange.prg:58–59) | corpus 8 `M` (`ACE.prg` 6, `AF_NETDES`, `ADS_MAX_KEY_LENGTH`) | cause `xsparser:Q51` |

Next free: **Q52**. Existing quirks newly applied to VO entities: Q5 (EOF form for the last END-less VOSTRUCT/UNION, 297 `M`;
one-line form via entries 74–76, 2,624 `A`), Q3/Q12 (last DEFINE/GLOBAL, entries 90–95), Q19 (DEFINEs before documented
entities, 680 `A` plus 1,971 by entries 30/31), Q13 (`GLOBAL a, b`), Q14(a) (DEFINE before USING), Q26 (namespace popped at a
DEFINE/GLOBAL), Q4 (fixture `vo_init_filewide` and corpus fields), Q20/Q21 (`#ifdef` shapes).

### 8.2 Node shapes (Global Constraints list)

- Task 2: `DefineDeclaration : MemberDeclarationSyntax` (1048, 8 slots: Modifiers, DefineKeyword, Identifier, AssignToken (`:=`
  or `=`; a missing ASSIGN_OP when absent), Value (a missing name when absent), AsKeyword?, Type?, Eos); `GlobalDeclaration`
  (1049, 6 slots: AttributeLists, Modifiers, GlobalKeyword? (absent for a file-wide STATIC), ConstKeyword?, Declarators
  (`SeparatedSyntaxList<VariableDeclaratorSyntax>`), Eos).
- Task 3: `DllDeclaration` (1050, 12 slots: AttributeLists, Modifiers, DllKeyword, Keyword (FUNCTION/PROCEDURE), Identifier,
  ParameterList?, AsKeyword?, ReturnType?, CallingConvention?, ColonToken, **Target?** (optional, Ruling T3-1), Eos);
  `DllTarget : XsSyntaxNode` (1051, 11 slots: DllName, ExtensionDot?, Extension?, Ordinal? (REAL_CONST `.123`), EntryDot?,
  EntryPoint?, AddressToken?, Number?, HintToken? (NEQ2), HintNumber?, CharSet?).
- Task 4: `VoStructDeclaration` (kinds `VoStructDeclaration` 1052 / `VoUnionDeclaration` 1053, 10 slots: Modifiers, Keyword,
  NamespacePrefix?, NamespaceDot?, Identifier, AlignKeyword?, Alignment?, Eos, Members, End?); `VoStructMemberDeclaration`
  (1054, 9 slots: MemberKeyword, DimKeyword?, **Identifier?** (optional for the one-diagnostic placeholder member, Ruling
  T4-1), OpenBracketToken?, Dimensions, CloseBracketToken?, AsKeyword? (AS or IS), Type?, Eos). No `][` arraysub form (Ruling
  T4-2). `s_blockEntityKeywords` / `BlockEntityKeyword()` and the END-line run of `ParseSkippedEntity` are removed.
- Task 5: `FunctionDeclaration` **14 → 16 slots** (generator `GetSlotCount`): AttributeLists, Modifiers, **InitExitPrefix?**
  (INIT/EXIT before FUNCTION/PROCEDURE), Keyword, Identifier, TypeParameterList?, ParameterList?, AsKeyword?, ReturnType?,
  ConstraintClauses, CallingConvention?, ExpressionBody?, **InitExitClause?** (INIT1/INIT2/INIT3/EXIT; `_INIT1` lexes as INIT1),
  Eos, Body, End?; `FileWideVariableDeclaration` (1055, 5 slots: Keyword (MEMVAR/FIELD/PUBLIC), Variables, InKeyword?, Alias?,
  Eos); `MemvarDeclarator : XsSyntaxNode` (1056, 7 slots: AmpToken?, Identifier, OpenBracketToken?, Dimensions,
  CloseBracketToken?, AssignToken?, Initializer?; no AS clause, XSharp.g4 `memvar`).
- Tasks 1, 6, 7: no node shape change. Task 6 adds parser state (`_inTypeMember`) and `IsAtMemberBoundary(inBody, inTypeMember)`.
- Adapter (no node change): `_declarationStarts` (`EntityBuilder.cs`) is recorded for every `AddVariables` entity, so class
  Fields as well as VOGlobals; the following-entity and USING end rules see the declaration line start for fields too (§10;
  goldens unchanged).

Hand-written factory calls, `XsIncrementalParser.WithMembers` / `ScanMayCrossRange` (DEFINE, GLOBAL with keyword, _DLL and
VOSTRUCT/UNION are scan stops; a file-wide STATIC and a file-wide variable are not), `TreeDump.Shape`, `TestTrees` and
`NodeModelTests` were updated in the tasks that changed the nodes.

### 8.3 Goldens and fixtures

Every regeneration (Tasks 1–6, all goldens with the existing old side) left the committed goldens byte-identical except:

- **changed**: `member_signatures.old.json` (Task 1: the generic explicit-interface members moved out, `Collect(n, ...)` and the
  VO `FindOwner => SELF CLASS VoStore` added); `oracle_gap.old.json` (Task 3: the fixture's gap moved from `_DLL FUNCTION Beep` to
  the typed literal array `? <INT>{1, 2}`, Ruling T3-2, with `OracleTests`/`DiffRunTests` texts).
- **new fixtures with goldens**: `member_signatures_q38.prg` (T1), `vo_defines_globals.prg` (T2), `vo_dll.prg` (T3),
  `vo_structs.prg` (T4), `vo_init_filewide.prg` (T5), `field_lines.prg` (T6).

`fixture-allowlist.json` 273 → 342 (net +69: 81 entries new or rewritten, 12 removed or rewritten — the 4 keyless Q38 entries
moved to `member_signatures_q38.prg`, 8 `member_signatures.prg` entries got recomputed offsets). New or rewritten by quirk: Q5 23,
Q4 13, Q42 6, Q13 6, Q39 5, Q26 5, Q48 5, Q38 4, Q47 4, Q45 3, Q44 3, Q3 2, Q43 1, Q46 1. `expected-unsupported.json`: entries for the six new fixtures (empty
except `vo_init_filewide` 3 — MEMVAR/FIELD lines inside a VO class, Ruling T5-1 — and `field_lines` 2 — the PRIVATE/PUBLIC
memvar pins of Q48); `vo_entities` and the `locals` Entities lists emptied (Tasks 2–4); `oracle_gap`'s VODLL line removed (Task 3).
No fixture or golden change in Task 8.

## 9. Cost

Release builds, `XSharp.Syntax.Bench.exe --all --net48 --seed 4711`, pinned to the P-cores, the two runs one after the other with
nothing else running. Before: a scratch worktree at `44657d105c` in the session scratchpad (W2 §9 procedure: the bootstrap
compiler `Artifacts\bin\csc` copied in, the old-side DLLs copied from this branch's `Artifacts\Shared\Release` and `Debug`,
since XsParser is unchanged), removed afterwards with `git worktree remove`. After: `9ab838c8af` plus the Task 8 working tree
(stress specials and baseline only). Evidence `bench-before.json`, `bench-after.json`.

| Measurement | Before W3 (`44657d105c`) | After W3 (`9ab838c8af`) |
|---|---:|---:|
| **net48 incremental p95 with `GetParseDiagnostics`, aggregate (Gate 0, limit 10 ms)** | 4.637 | **3.327** |
| net48 `WithChangedText` p50 / p95 | 0.165 / 2.122 | 0.174 / 1.693 |
| net48 edits over 10 ms (with diagnostics) of 2,000 | 55 | 44 |
| net48 per document, with diagnostics p95: concat-core / concat-vo | 3.375 / 6.330 | 2.788 / 3.977 |
| net9 per document (`incremental.perDocument`), p95 / with diagnostics: Core 10k | 1.048 / 3.288 | 0.686 / 1.032 |
| net9 per document, p95 / with diagnostics: **VO 10k** (reported only) | 0.486 / 3.346 | 0.482 / **4.724** |
| net9 real-corpus 10k aggregate p95 / with diagnostics | 0.958 / 3.346 | 0.659 / 3.308 |
| **full parse new parser, net48 (ms)** | 3,262 | **3,247** |
| **lex + XsParser, net48, same run (ms)** | 10,729 | **10,060** |
| full parse new parser, net9 BenchmarkDotNet (ms) | 1,976 | 1,829 |
| ANTLR + transform, net9 (ms) | 73,017 | 72,368 |
| `codeAnalysisLoadMs` | 226.1 | 201.0 |
| bench runtime (s) | 2,149 | 2,088 |

**Gate 0** (spec §2.1 item 3): incremental p95 3.33 ms < 10 ms; full parse 3,247 ms ≤ lex + XsParser 10,060 ms. **Pass.** The
before column is the W2 final code measured again (W2 §9 measured it at 4.93 ms / 3,208 ms; the spread of the net48 aggregate
between runs of nearly the same parser is about 0.3 ms). The aggregate improves by more than that spread; not analysed
further, probably because edits in VO SDK files no longer land in long skipped-entity runs (DEFINE, VOSTRUCT, _DLL blocks) whose
skipped tokens carry diagnostics. The two VO measurements of this run point in opposite directions: the net9 VO 10k document
with diagnostics rises from 3.35 ms to 4.72 ms (W2 after: 3.71 ms on the before code), while the net48 concat-vo document with
diagnostics falls from 6.33 ms to 3.98 ms. The net9 number stays below 10 ms and is reported only (user decision 2026-10-16);
its rise is recorded and not analysed in W3 (Ruling T8-3, concern 5), so the Gate 1 perf step should look there first. In both runs `XsParserBaseline` reports one failed file (`C431.prg`,
NullReferenceException in XsParser, as in W1/W2), left out of both runs alike.

**Outcomes** (net48 keystroke runs, 2,000 edits): before IncrementalMember 1,667, IncrementalMemberRange 214, Incremental 78,
IncrementalRange 22, PreprocessorTrivia 18, NoContainingEntity 1; after IncrementalMember 1,654, IncrementalMemberRange 227, the
rest unchanged.

### 9.1 DEFINE-heavy files in the full-parse comparison

The corpus has 28,722 DEFINE lines in 208 files; the 15 files with the most hold 20,320 of them (VO SDK headers, the typed
SDK's `Win32Defines.prg`, VFP `Defines.prg`). Before W3 each DEFINE line was a skipped entity; now its value is parsed as an
expression. Their full parse with the new parser, per file (net9 Release, `XsSyntaxTree.ParseText` in Ide mode through a scratch
harness that loads the two builds by reflection; 5 warm-up parses, 60 timed parses; median / minimum ms; pinned; full output with
a second 20-run pass in `define-files-parse.txt`):

| File | DEFINE lines / lines | Before median / min | After median / min |
|---|---:|---:|---:|
| VOSdkTyped `Win32/Win32Defines.prg` | 5,925 / 6,449 | 31.7 / 15.7 | 46.9 / 19.6 |
| VOSDK `WinUser.prg` | 2,518 / 4,979 | 21.7 / 8.6 | 21.7 / 8.5 |
| VOSDK `WinNT.prg` | 1,599 / 3,334 | 14.7 / 5.2 | 11.2 / 5.5 |
| VOSDK `CommCtrl.prg` | 1,552 / 3,066 | 20.9 / 7.0 | 17.3 / 6.6 |
| VOSDK `WinGDI.prg` | 1,264 / 3,652 | 17.2 / 6.2 | 15.2 / 6.4 |
| VOSDK `SQLExt.prg` / VOSdkTyped `SQLExt.prg` | 1,054 / 1,356, 1,054 / 1,072 | 4.0 / 3.6, 3.5 / 3.1 | 4.6 / 3.7, 3.6 / 3.2 |
| VOSDK `WinError.prg` | 992 / 994 | 3.2 / 2.9 | 3.3 / 3.0 |
| VOSDK `MMSystem.prg`, `RAS.prg`, `TAPI.prg`, `WININET.prg`, `WinBase.prg`, `Richedit.prg`, VFP `Defines.prg` | 438–855 each | 3.1–12.5 / 2.7–5.2 | 2.9–13.8 / 2.7–5.5 |
| controls without VO entities: `ACE.prg`, `Usual.prg`, `DataWindow.prg` | 0 | 49.4 / 18.0, 26.8 / 9.7, 7.2 / 5.2 | 49.0 / 18.4, 22.4 / 9.7, 7.9 / 5.3 |

The medians spread widely (GC during repeated parses of the same text; the 20-run pass had `Win32Defines.prg` at 45.8 / 30.4
before and 47.8 / 22.6 after), so only the minima are comparable: every file is within ±10 % of its before value except
`Win32Defines.prg` (+25 % in this pass, −26 % in the 20-run pass). Parsing DEFINE values as expressions costs no measurable time
against skipping the lines, and the corpus total (net48, above) is unchanged (3,262 → 3,247 ms).

## 10. Known gaps and deliberate deviations

- Typed literal arrays `<CHAR>{ ' ' }` (a `GLOBAL` initializer in `String.prg`) stay an expression gap; the GLOBAL parses with an
  error on that line only (Ruling T2-1, W5).
- A file-wide STATIC variable gives no IDE entity, as XsParser (Ruling T2-2).
- XsParser keeps an END-less VO class open across DEFINE/GLOBAL/FUNCTION, so a later `METHOD … CLASS C` gets parent C there;
  the adapter ends the class (Ruling T2-3). Pre-existing for FUNCTION; no new corpus line in W3 (§6.4).
- `DllDeclaration.Target` optional (Ruling T3-1); `IsDllNameAt` is stricter than XsParser (identifierString only; no corpus
  effect); `_DLL METHOD/ACCESS/ASSIGN/CONSTRUCTOR/DESTRUCTOR` stay skipped entities (no corpus occurrence); a target with a
  missing `:` has no golden (XsParser would read the DLL name as the colon).
- VOSTRUCT: a header without MEMBER lines gets one placeholder member (one diagnostic, Ruling T4-1); `][` dimensions (Ruling
  T4-2) and brackets without DIM are skipped tokens on the line; a `#` line between members does not end the struct (Ruling
  T4-4); `ALIGN` behind UNION is skipped.
- MEMVAR/FIELD inside an END-less VO class stay skipped members (Ruling T5-1; three expected-unsupported lines); `INIT
  FUNCTION`/`EXIT FUNCTION` are accepted per XSharp.g4 although XsParser knows only the PROCEDURE form, so `init function f()` is an
  entity XsParser lacks (Ruling T5-2, no corpus occurrence; the compiler rejects INIT/EXIT on functions anyway); file-wide
  PUBLIC only in the non-Fox form.
- Type member bodies (Rulings T6-2, T6-3): a `modifiers name` line ends the body unless the modifier set is exactly `{STATIC}` or
  `{PRIVATE}`/`{PUBLIC}` without a type clause; `STATIC CONST x := 1 AS INT` is **not** a legal static local constant (the
  XSharp.g4 `localdecl` alternative 3 has the predicate `!IsKeyword(La(2))`, and CONST is a keyword), so in a type body ANTLR,
  XsParser and the new parser agree that it ends the body. Undocumented gap until this review: inside a top-level FUNCTION the
  new parser keeps the same line as a statement, while ANTLR ends the function and reads a file-wide STATIC (`voglobal`
  alternative 2); no corpus occurrence (no V line of that shape). Inside a top-level FUNCTION, a VO `METHOD … CLASS c` outside a
  type and properties/events outside a type only EXPORT/PROTECT/HIDDEN/INSTANCE end the body. With memvars on (FoxPro),
  `PRIVATE x := 1 AS INT` is a statement but ends the body (Task 6 deferred minor, W4).
- VODLL and the end-of-file rule: the adapter applies the end-of-file rule to a VODLL that is the last entity of the file
  (`EntityBuilder.cs`, `ApplyEndOfFileRule`; XsParser.prg:432 `!HasEndKeyword` → `WithEnd(lasttoken)`). For VODLL this is an
  XsParser convention (golden `SingleLine` false), reproduced as such; the same mechanism for VODefine/VOGlobal (`SingleLine`
  true) is the quirk Q3/Q12 (allowlist entries 90–95), not a convention.
- Declaration starts (`_declarationStarts`, `EntityBuilder.cs`, `AddVariables`): the start of the full declaration line (first
  token: attribute list, modifiers, GLOBAL) is recorded for the entities of `AddVariables`, which since W3 are VOGlobals and
  also class Fields, so the following-entity and USING end rules (`DeclarationStart`) see the line start for fields too;
  goldens are unchanged (final review).
- Q42 is no longer reproduced (§8.1); Q47 is not mirrored (the IDE's keyword matching would see INIT instead of PROCEDURE in
  XsParser's view).
- W2 §10 items (missing accessor END diagnostics, comma lambdas, P4, Q40, the property/event header asymmetry) are unchanged.

## 11. Concerns and open follow-ups

1. **`R864.prg` is the fifth new V line**; Rulings T2-4/T5-3 name C914, C673, C688 and R721. It is the same class (ANTLR's
   first error, ordinal 16, is the body-level `public MyPublic as string`; the new side used to end the function there, Task 6
   made it a statement) and was accepted with their reason; Ruling T8-2 names it. W4 decides memvars.
2. **Q48 stays provisional** (Ruling T6-1): 33 corpus lines carry it; W4 decides together with HasMemVars whether it stays or
   the boundary changes (then the Q48 fixture entries and the 2 expected-unsupported pins are rewritten).
3. **Gate A residue** (§4.2): `cascade` 1,248, `unattributed` 195, `if-contains` 161, `if-region` 10 — W1/W2 classes; W3
   added only the 26 `#ifdef` lines of VO entities (§6.2), no `cascade` or `unattributed` line.
4. The standing harness keeps 20 known exceptions (Ruling T7-1); none is `gone`, none new.
5. **VO measurements point both ways** (§9, Ruling T8-3): the net9 VO 10k per-document p95 with diagnostics (reported only)
   rose from 3.35 to 4.72 ms, while the net48 concat-vo per-document p95 with diagnostics fell from 6.33 to 3.98 ms and Gate 0's
   aggregate from 4.64 to 3.33 ms. The net9 rise is recorded, not analysed in W3; it stays far below 10 ms. The Gate 1 perf
   step should start there (net9 VO 10k document, with diagnostics).
6. **Test suite before-time**: the 9,265-test suite of `44657d105c` took 3 m 7 s twice in the scratch worktree (under `%TEMP%`),
   while W2 measured nearly the same code at 2 m 15 s in the repository; the scratch number is an environment effect, so the
   W3 comparison is against W2's 2 m 15 s (§13).
7. **Final review** (Rulings F-1, F-2): the Q48 cause rule is now bound to the adapter's statement set (STATIC, or PRIVATE/PUBLIC
   without a type clause) by the old field's source line; W4, which decides Q48 with HasMemVars, is the wave most likely to
   regress it, so the negative cases of `Attribute_MemberLineField_RequiresAdapterStatementLine` must change with that decision.

## 12. Rulings

Every `Ruling` line of the ledger (`.superpowers/sdd/2026-10-18-parser-phase1-sp2-w3/progress.md`), verbatim and in ledger
order (34 lines; T8-2 and T8-3 were added by the controller after the Task 8 run, F-1 and F-2 after the final review); each states its cost if wrong. A status note follows where a later task or this report changed or settled it.

**Pre-flight**

- **P1** — Ruling P1: Task 2 makes only `STATIC [CONST] name` (XSharp.g4 voglobal alt 2) a file-level GlobalDeclaration; `PUBLIC name` at file level is Task 5's FileWideVariableDeclaration; `INTERNAL name` at file level matches no grammar rule and stays a skipped entity. Neither STATIC-var nor PUBLIC/MEMVAR/FIELD lines become top-level-only entities (inside a VO class they stay fields, XsParser parent rule) — the plan's T2 wording "STATIC/INTERNAL/PUBLIC + name" contradicts T5 and the grammar — cost if wrong: one more form recognised in T2 instead of T5.
- **P2** — Ruling P2: implementers leave their changes uncommitted (plan Global Constraints); the controller commits after the report with the plan's message, then packages BASE..HEAD for review; fix rounds likewise — the plan is explicit and the user's commit grant is to the controller — cost if wrong: none (same commits, different hand).
- **P3** — Ruling P3: Task 7 decides the member-kind removal from a `--no-oracle` corpus run on the Task 6 head (cause counts in report.json); if any member-kind M line is left, the cause stays and Task 8 reports it — cost if wrong: one cause rule removed a task early/late. *Status: 0 member-kind lines; the cause is retired (§5.1).*
- **P4** — Ruling P4: T1 `Mixed_ArrayAndLambda` asserts the shape in the notation TreeDump.Shape actually produces (an object initializer whose elements are an Array of 2 and a Lambda with 1 parameter); the plan's string is indicative — cost if wrong: none.

**Task 1**

- **T1-1** — Ruling T1-1: the 6 corpus Blocks mismatches of Q42 (C184.prg, C185.prg: children[0], closed) are expected by plan Task 1 (the adapter stops reproducing Q42); Task 7 adds an `xsparser:Q42` cause rule (or an allowlist entry with old/new regex) and Task 8 accepts them — R18 — cost if wrong: 6 lines stay unattributed until W5. *Status: cause `xsparser:Q42` (Task 7), accepted (§6.2).*
- **T1-2** — Ruling T1-2: the event truncation samples "EVENT E AS T\nADD" and "EVENT E AS T ADD" are VO-valid like the property sample (W2 Ruling F-1: missing accessor END gives no diagnostic) and stay out of the NotEmpty assert — cost if wrong: two asserts weaker until W5 decides F-1.
- **T1-3** — Ruling T1-3: the fixture-allowlist format has no `key` property; "name a key or field" in the Global Constraints means: narrow by field/entityKind where the diff has one; the Q38 split delivers file scope — cost if wrong: none for W3.

**Task 2**

- **T2-1** — Ruling T2-1: typed literal arrays `<CHAR>{ ' ' }` (String.prg GLOBAL initializer) stay an expression gap for W5; the GLOBAL parses with an error on that line only — W2/W5 expression rule (spec §4.1) — cost if wrong: one diagnostic/V line until W5.
- **T2-2** — Ruling T2-2: file-wide STATIC variables produce no IDE entity, as XsParser's golden shows — R18 follows XsParser's output — cost if wrong: none (no old element to compare).
- **T2-3** — Ruling T2-3: XsParser keeps an END-less VO class open across DEFINE/GLOBAL/FUNCTION so a later `METHOD … CLASS C` gets parent C; the adapter does not (pre-existing gap, same with FUNCTION in between); catalogue it in Task 8 if corpus lines show it — cost if wrong: some parent-path M lines in Task 8. *Status: no new corpus line (no new `cascade`/`unattributed` M line, §6.4); not catalogued.*
- **T2-4** — Ruling T2-4: the new V line C914.prg (ANTLR error from a `PUBLIC ppp` memvar statement inside a function, new side ok) is a W4 memvar/HasMemVars case; Task 8 accepts it with that reason — cost if wrong: one V line. *Status: accepted (§6.3).*
- **T2-5** — Ruling T2-5: the 10 remaining unattributed corpus lines (Q43 C150, VODefine before USING Q14a shape, block-comment tokenBefore, `512 IS DWORD` initializer R737) go to Task 7 (cause rules) / Task 8 (accept or route back) — cost if wrong: a fix round later. *Status: attributed by Task 7 (Q43, Q14a, Q51, Q50) and accepted; none routed back.*

**Task 3**

- **T3-1** — Ruling T3-1: DllDeclarationSyntax.Target is optional (a missing ':' gives one diagnostic, not two) — deviation from the brief's required field, accepted for recovery quality — cost if wrong: one slot made required later.
- **T3-2** — Ruling T3-2: the oracle_gap fixture's gap moves from the `_DLL` line to a typed literal array `<INT>{…}` (a W5 gap), with OracleTests/DiffRunTests texts updated — the fixture must keep exercising an oracle disagreement — cost if wrong: fixture text churn when W5 closes typed arrays.
- **T3-3** — Ruling T3-3: the 33 unattributed VODLL parameter diffs (XsParser's parameter loop stops at `IS`) get a cause rule in Task 7 (same class as the baselined `LB_IS` line) — cost if wrong: lines stay unattributed until Task 8 review. *Status: quirk Q49, cause `xsparser:Q49` (36 lines).*
- **T3-4** — Ruling T3-4: the VODLL SourceCode truncation is an XsParser quirk, not a convention (ParseVODLL reads the DLL name and one `.name` only) — spec §4.2/R18 forbids reproducing quirks; the brief's parenthetical meant "through the entry name" — the adapter emits the header through the entry point / ordinal (and #n hint / charset as the source has them up to the last target token), quirk Q44 with fixture-allowlist entries on sourceCode; Task 7 adds an allowlist entry or cause for the corpus lines (new = old + ".entry"/".123") — cost if wrong: a few lines of DllSourceEnd and corpus M lines in Task 8. *Status: cause `xsparser:Q44` (Ruling T7-3), 55 lines accepted.*

**Task 4**

- **T4-1** — Ruling T4-1: VoStructMemberDeclarationSyntax.Identifier optional and a header without MEMBER lines gets one placeholder member with a missing MEMBER keyword (exactly one diagnostic) — the grammar wants Members+, this keeps one diagnostic and the round trip — cost if wrong: one node shape detail.
- **T4-2** — Ruling T4-2: the `][` arraysub form stays unsupported (same gap as VariableDeclaratorSyntax, no corpus occurrence) — cost if wrong: diagnostics on such lines until W5.
- **T4-3** — Ruling T4-3: Task 7 gets cause rules/allowlist entries for Q45 (interfaces), Q46 (namespace) and the Q5 shape "VOSTRUCT/UNION as the last type of its file" — cost if wrong: M lines in Task 8. *Status: entry 89 (Q45), cause Q46, Q5 EOF form (`oldLastTypeToEof`).*
- **T4-4** — Ruling T4-4: a preprocessor line between MEMBER lines does not end the VOSTRUCT (directives are leading trivia; XsParser behaves the same) — deviation from the plan text "ends at a `#` line" — the IDE view follows XsParser (R18), the parser cannot see trivia lines as boundaries — cost if wrong: a struct extends over a #define between members.

**Task 5**

- **T5-1** — Ruling T5-1: MEMVAR/FIELD lines inside a VO class stay skipped members of the class (3 expected-unsupported lines in vo_init_filewide) — memvar statements are W4 — cost if wrong: unsupported lines until W4.
- **T5-2** — Ruling T5-2: `INIT FUNCTION` / `EXIT FUNCTION` are accepted per XSharp.g4 funcproc although XsParser only knows the PROCEDURE form — grammar is the parser's authority; the IDE side has no corpus occurrence — cost if wrong: one more accepted form.
- **T5-3** — Ruling T5-3: the 4 new V lines (C673, C688, C914, R721; ANTLR error from body-level PRIVATE/PUBLIC memvar statements, new ok) are the W4 HasMemVars/memvar question; Task 8 accepts them with that reason — cost if wrong: four V lines carried to W4. *Status: accepted, together with `R864.prg` of the same class (§6.3, Ruling T8-2).*

**Task 6**

- **T6-1** — Ruling T6-1: Q48 is provisional — with memvars off, ANTLR may also read `PRIVATE x := 1` in a type method as a class variable (the W0 note: the new parser accepts PRIVATE/PUBLIC regardless of HasMemVars); plan Review Focus 3 mandates statements for W3, W4 decides together with HasMemVars whether Q48 stays or the boundary changes — cost if wrong: Q48 withdrawn/renumbered and five fixture entries rewritten in W4.
- **T6-2** — Ruling T6-2: in a type member body a `modifiers name` line is a boundary unless the modifier set is exactly {STATIC} or exactly {PRIVATE}/{PUBLIC} without a type clause (no X# statement starts with two modifiers, XSharp.g4 localdecl/memvardecl) — matches the brief's intent and XsParser — cost if wrong: a statement form with two modifiers would end a body.
- **T6-3** — Ruling T6-3: the type-clause scan counts AS anywhere at depth 0 but IS only directly behind the name or its [dims] (VO `name IS struct`); the plan text "AS or IS clause anywhere" would end a method at `PRIVATE lOk := o IS Foo` — the plan's purpose is the AS/IS *clause*, not a type-check expression — cost if wrong: an `x := … IS T` field line without AS stays a statement.

**Task 7**

- **T7-1** — Ruling T7-1: the harness's 17 unconfirmed matches of R2 entries 42, 44/49/54, 58–60 (12 old accepted A lines, 5 new from Task 4 in Structures.prg/WinNT.prg) are real XsParser quirks caught by an entry written for another quirk: the harness gets an explicit known-exceptions list (file, entry, field, the quirk that explains it), so it exits 0 and any new unconfirmed match still fails — narrowing the R2 entries now risks re-opening hundreds of frozen lines — cost if wrong: a known list to maintain.
- **T7-2** — Ruling T7-2: add `when` entries (oldIsLastEntity, as W2 entries 83–88) for VODefine and VOGlobal span.stop/endLine/endColumn, confirmed by the Q3/Q12 formula (420/420) — Gate A wants allowlisting where a predicate expresses the quirk (W2 Ruling T6-2 precedent) — cost if wrong: 420 A lines back to M.
- **T7-3** — Ruling T7-3: Q44 stays a cause rule (an allowlist entry cannot express "new = old + suffix") — cost if wrong: ~55 M lines instead of A.

**Task 8**

- **T8-1** — Ruling T8-1: the git bundle backup (plan Task 8 Step 9) runs in the controller after the final whole-branch review, so the bundle contains the final fix wave — cost if wrong: none (a later bundle).
- **T8-2** — Ruling T8-2: the fifth new V line R864.prg (ANTLR error from a body-level `public MyPublic as string` memvar statement, new ok) belongs to the HasMemVars class of Rulings T2-4/T5-3 and is accepted with that reason — W4 decides memvars — cost if wrong: one V line carried to W4. *Status: accepted (§6.3).*
- **T8-3** — Ruling T8-3: the VO 10k per-document p95 with diagnostics (net9, reported only per the user decision of 2026-10-16) rising 3.35→4.72 ms is recorded, not analysed in W3 — Gate 0 aggregate improved (4.64→3.33 ms) — cost if wrong: a perf regression found later in the Gate 1 perf step. *Status: recorded in §9 with both VO directions of this run; Gate 1 perf step in §14.*

**Final review**

- **F-1** — Ruling F-1: Q48 requires the old field's source line to be exactly one of STATIC/PRIVATE/PUBLIC + name, and PRIVATE/PUBLIC without an AS type clause (the set the adapter keeps as statements, Ruling T6-2), with a negative test; one confirming corpus run, no re-accept — W4 is the wave most likely to cause such a regression — cost if wrong: some Q48 lines become cascade/unattributed. *Status: done in the final fix wave (`CauseAttributor.IsMemberLineFieldSource`, 13 new test cases); the confirming corpus run kept all 33 Q48 lines and exits 0 against the committed baseline (no re-accept).*
- **F-2** — Ruling F-2: final-review doc minors are fixed in the same fix wave (report §10 STATIC CONST wording and the top-level-function gap, VODLL end-of-file rule as XsParser convention (SingleLine false) vs Q3/Q12 for VODefine/VOGlobal, field declaration starts; README baseline entry ranges; Syntax.xml FileWide FoxPro wording; T3/T8 doc trivia); Q5 EOF new-value bound goes to the W5 cause-rule list and the adapter modifier/BlockTokens helper to W4 — cost if wrong: doc churn only. *Status: done (§6.4, §8.2, §10, §14).*

## 13. Test suite

`dotnet test Artifacts\bin\XSharpSyntax.Tests\Debug\net9.0\XSharp.Syntax.Tests.dll`, pinned to the P-cores:

| State | Tests | Failed | Test time (VSTest) | Wall |
|---|---:|---:|---:|---:|
| W2 report (`150f0abab7`) | 9,260 | 0 | 2 m 15 s | 138 s |
| Before W3 (`44657d105c`, scratch worktree, Debug build; two runs) | 9,265 | 0 | 3 m 7 s, 3 m 7 s | 191 s, 191 s |
| **After W3** (`9ab838c8af` + Task 8 working tree) | **9,402** | **0** | **2 m 3 s** | 127 s |
| After the final fix wave (`c6b2f74f7f` + fix wave, not pinned) | 9,415 | 0 | 2 m 20 s | |

The +137 tests are those of Tasks 1–7 (Task 1 9,274, Task 2 9,296, Task 3 9,314, Task 4 9,332, Task 5 9,355, Task 6 9,389,
Task 7 9,402); Task 8 adds none (the stress specials are not a test); the final fix wave adds the 13 cases of
`Attribute_MemberLineField_RequiresAdapterStatementLine` (Ruling F-1). The before-W3 time in the scratch worktree is an
environment effect (concern 6): W2 measured nearly the same code at 2 m 15 s in the repository.

## 14. Hand-over to W4–W5

Every open item by wave: the W2 §14 W4/W5 lists carried forward (counts updated to final-tn), the "Not in W3" rows (§3), the
open points of §10/§11 and the deferred minors of the W3 ledger.

**W4**

- Block lambdas `{ =>` at the end of a line with statements (LocalDeclarationStatement 56 / 2, ReturnStatement 12 / 2,
  ExpressionStatement 1 / 1).
- LOCAL FUNCTION/PROCEDURE inside methods: `entity: END FUNCTION` 43 / 5, `END PROCEDURE` 3 / 1, `entity: LOCAL` 25 / 3, `END
  CLASS` 15 / 3; most of the 1,248 `cascade` lines are in the four test files that contain them.
- FoxPro `PUBLIC`/`PRIVATE` memvar statements (`PRIVATE` 6 / 2, `PUBLIC` 9 / 2, §3; the `cascade` and Q48 lines of
  `CopyToTests.prg`, `CursorToXmlTests.prg`, `OtherTests.prg`); oracle options and `HasMemVars` for the 20 "ANTLR error, new ok"
  files (§7.2), including the 5 W3 V lines; the Q48 decision (Ruling T6-1, concern 2), including the memvars-on direction
  (FoxPro `PRIVATE x := 1 AS INT` is a statement there) and the `field_lines` expected-unsupported pins; the two Q48-shaped
  `nCounter` lines of `DbfCdxTests.prg`/`DbfTests.prg`.
- `FIELD` statements 33 / 6; MEMVAR/FIELD lines inside a VO class (Ruling T5-1, the three `vo_init_filewide` lines).
- Statement constructs inside members (`VAR` in IF 1,109 / 206, `TRY` 791, `SWITCH` 718, `BEGIN SEQUENCE` 520, `CATCH`, `THROW`,
  `BEGIN LOCK`, `QMARK`, …; oracle XS1073 `VAR` 130, `'TO' expected` 17, part of `'identifier' expected` 329 and unexpected `{` 17);
  `'KALIGNMENT'`, `'UGLOBAL'`.
- A lone END of an opaque block inside an accessor body ends the accessor early (W2 Rulings T3-2, T3-4).
- Clean-ups: BlockBuilder accessor END emission duplicates `Close`'s; `IsEndOfStatementKind` duplicates `IsEndOfStatement`;
  `_inTypeMember` restored without try/finally (add a comment that the parser does not throw); an adapter helper for the
  modifier → BlockTokens copy that `AddDefine`, `AddDll` and `AddVoStruct` repeat (final review).
- Deferred test/fixture minors of W3: a test for a single lone END after an accessor (GET … END then END CLASS); the Q42
  fixture entries narrowed only by file + field + value; `ParserLambdaTests` local `ParseExpr` shadows `TestParser.ParseExpr`
  (rename); `Edit_GlobalToStaticBehindVoClass` without `LastParseWasIncremental`/outcome assert; tests for file-level `STATIC DIM
  a[3]` and a diagnostic count for `DEFINE X 5`; `PUBLIC GLOBAL USING x` now a GlobalDeclaration with a variable USING (invalid
  input: guard or note); Q45/Q5
  fixture entries without per-entity narrowing; tests for a nameless `VOSTRUCT`/`[A] VOSTRUCT` + MEMBER + END VOSTRUCT, a stray
  END VOSTRUCT line in the adapter, a dotted-name struct in BEGIN NAMESPACE and a MEMBER without AS; a diagnostic-count assert
  in `FileWide_MemvarFieldBehindVoClassDoNotEndIt`; `ParseFunction` INIT/EXIT prefix readability and the repeated Q47 reason;
  the Q48 fixture entries are file-wide (option: own fixture for METHOD Statements); tests for `STATIC x AS INT` staying a
  statement in a type method and `PRIVATE a := 1, b IS Foo` being a field; harness: the `dont_write_bytecode` comment
  overstates, a stale known exception prints `gone` without failing.

**W5**

- Diagnostics: missing accessor END / END PROPERTY / END EVENT, zero-accessor property, mismatched accessor END keyword (W2
  Ruling F-1); a better message than "PLUS expected" for a missing operator token.
- C677 VO `[ParamArray]` string-form attribute lists (14 U diffs, W2 Ruling T6-9); `unexpected ':' in PropertyDeclaration` 24 / 3
  (`global::`, W2 Ruling F-5); the `… in ClassDeclaration` rows (14 rows, 36 diffs, 7 files); `entity: RETURN` 6 / 1,
  `entity: statement or expression at entity level` 17 / 9, `entity: unexpected token COLON` 4 / 2.
- `unexpected '?' in PropertyDeclaration` 85 / 16, `':' in MethodDeclaration` 10 / 2, `'METHOD' in AccessDeclaration` 5 / 2, the
  C461 rows (now also `'}' in DefineDeclaration` 2 / 1); oracle `')' expected` 53 and unexpected `?` 11.
- `entity: DEFINE CLASS` 9 / 7 (FoxPro); `unexpected ':' / '{' / 'A' in FieldDeclaration` (C514 `GLOBAL::`, `TestData.prg`
  multi-dim array literal, R896 XPP `NEW VAR`).
- Typed literal arrays `<T>{…}` (Ruling T2-1; `String.prg` GLOBAL; the `oracle_gap` fixture, Ruling T3-2); when they land,
  restore the typed-array line `<CHAR>{ ' ' }` in `ParserVoEntityTests.Global_Forms` (Task 2 deferred minor; the test uses
  `{ ' ' }` today and `Global_TypedArrayInitializer_DegradesOnItsLine` pins the degradation); the `][` arraysub form for VOSTRUCT
  members and declarators (Ruling T4-2).
- Lambdas: comma-separated bodies, REF/OUT/IN/PARAMS parameters (W2 Ruling T5-2), mixed typed/untyped parameters.
- `C431.prg` `GETSET` UDC property.
- Q16 `IsExpressionCutAtComparison`: require the cut inside an unclosed bracket; `ParseAttributeLists` overshoot fallback.
- Cause-rule tightening (Task 7 deferred minors): the Q14a USING form is not header-only; Q42/Q41/Q43 test gaps; entry 82
  `\]$` vs `\z`; Q50 has no source check. (Q48 now requires the STATIC/PRIVATE/PUBLIC old field source, Ruling F-1.) Q5 EOF
  form (final review): also require the new end not before the start of the type's last old child entity.
- `IsDllNameAt` stricter than XsParser (no corpus effect); a `_DLL` target with a missing `:` has no golden.

**W3–W5, not assigned to one wave** (Gate A residue, §4.2): `unattributed` 195, `if-contains` 161, `if-region` 10, `cascade`
beyond the W4 files above.

**Perf step** (only if the net48 incremental p95 approaches the 10 ms limit): `IsAtAccessorBodyEnd` up to three bracket-group
scans per statement; `HasTypeClauseOnLine` scans the logical line of every `PRIVATE`/`PUBLIC` statement in a type member body.

**Gate 1 perf step** (Ruling T8-3): start with the net9 VO 10k per-document p95 with diagnostics, 3.35 → 4.72 ms in W3 (the
net48 concat-vo document with diagnostics went the other way, 6.33 → 3.98 ms; §9, concern 5).

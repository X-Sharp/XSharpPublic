# Phase 1 SP2 W2 Report: Members and Attributes

| | |
|---|---|
| **Status** | Wave report of W2 (spec §5 row W2, §4.4), plan Task 6 |
| **Date** | 2026-10-18 |
| **Spec** | `2026-10-14-parser-phase1-sp2-grammar-gaps-design.md` (§2 gates, §4.2 adapter and quirk catalogue, §4.4 wave procedure) |
| **Plan** | `docs/superpowers/plans/2026-10-17-parser-phase1-sp2-w2.md` (plan commit `1f9aa81c01`, code base `65bfb708a7`) |
| **Basis** | W1 report `2026-10-16-parser-phase1-sp2-w1-report.md` (cited as W1); report 1 / report 2 (R1, R2) for the quirk catalogue |
| **Branch** | `feature/parser-phase1-diff`. Measured state: the Task 6 commit `150f0abab7` (runner attribution, allowlist, baseline, stress specials; §5) on top of `f78c49f6fa` (Task 5); the new parser and the adapter of `150f0abab7` are those of `f78c49f6fa`. Final code state of W2: `e48c3a5316` (Task 3 fix round 1, an incremental-only change: full-parse corpus output and the baseline are unchanged; §11 concern 1) |
| **Corpus** | Core/VO, 2,358 files (unchanged since R1) |
| **Old side** | `Artifacts\Shared\Debug\XSharp.VSParser.dll` (2026-10-14 19:00:47) and `XSharp.CodeModel.dll` (19:00:50), as in W0/W1; not rebuilt |
| **Evidence** | `phase1-evidence/sp2-w2/`: `report.json.gz` and `report.md` of the final run (final-tn), `self-check.md`, `bench-before.json` / `bench-after.json` (§9), `accepted-files.tsv` (every accepted file with its entries and reasons, §6), `when-entries-harness.py` and its output `when-entries-confirmed.txt` (§5.3), `oracle-first-diagnostic.txt` (§7) |

## 1. Result

**Attribute lists, member signatures (generic, explicit-interface, extension, `CONST`/`...` parameters, `=>` bodies,
`CONSTRUCTOR … AS VOID`), multi-line and indexed PROPERTY with accessors, EVENT, OPERATOR, DESTRUCTOR and single-line
lambdas are real nodes now. The corpus run with the oracle exits 0 against the updated baseline, with zero crashes.
Unsupported drops from 70,458 to 44,544 and Mismatch from 3,081 to 2,400; the causes `attributes` and `member-kind` are
gone.**

| Run | Unsupported | Allowlisted | Mismatch | A lines | V lines | Crash | Exit |
|---|---:|---:|---:|---:|---:|---:|---:|
| Before W2 (W1 final, `65bfb708a7` baseline) | 70,458 | 56,259 | 3,081 | 4,626 | 1,206 | 0 | 0 |
| **After W2** (final-tn, new baseline) | **44,544** | **60,790** | **2,400** | **6,602** | **912** | **0** | **0** |
| Change | −25,914 | +4,531 | −681 | +1,976 | −294 | 0 | |

- **Construct list** (§3): every W2 row is at 0 except the C677 residue of the two `attributes in Method/ConstructorDeclaration`
  rows (7 + 7 diffs, VO `[ParamArray]` lexed as a bracketed string, concern 2) and rows whose leftover diffs are other
  constructs with the same name (`':' in PropertyDeclaration` 24: `global::` expressions in GET bodies, W5;
  `'INT' in MethodDeclaration` 2: C461, W5 as planned). The "Not in W2" rows are unchanged in kind.
- **Accepted** (§6): 223 new and 7 changed `M` entries, 1,976 new and 8 changed `A` entries and 191 unsupported+ counts in 359
  files, each file accepted alone with `--accept <file>` after review. No new or changed `V` line.
- **Runner** (§5): the `attributes` rules are retired, `member-kind` keeps only VOSTRUCT/UNION members, and the attributor has
  causes for Q16, Q19 (continuation form), Q24 (`baseTypeName`), Q32, Q34, Q38, Q39, Q40 and Q41; one new allowlistable
  predicate (`oldCustomAttributesWithTrivia`) and seven `when` entries (82–88) freeze 1,407 diffs, all 1,407 confirmed by an
  independent formula.
- **New quirks** (§8.1): Q34–Q42 (Q34–Q40 named in Tasks 1–2, Q41 by the controller's ruling, Q42 by the final-review ruling,
  catalogued here; next free Q43).
- **Oracle** (§7): "ANTLR ok, new error" 1,191 → 897; the W2 first-diagnostic rows (`[` 298 files, PROPERTY 104,
  `[assembly` 39, DESTRUCTOR 20, EVENT 10, OPERATOR 5, `<` 6) are all gone; 294 V lines fixed, none new.
- **Cost** (§9): Gate 0 passes. net48 incremental p95 with diagnostics 4.93 ms (limit 10; before W2 4.70), full parse net48 3,208 ms vs lex + XsParser 10,038 ms. The VO 10k document alone (reported only): net9 p95 with diagnostics 3.71 ms (before 14.89). Test suite 9,260 tests in 2 m 15 s at `150f0abab7` (before 9,108 in 2 m 11 s; W1 9,096 in 2 m 1 s); 9,265 tests after
  `e48c3a5316` (5 new incremental cases, §13).
- **Concerns** (§11): the stress run with the W2 specials found 1 incremental mismatch at `150f0abab7` (`ArrayBase.prg:190`,
  multi-line PROPERTY), a Task 3 defect fixed in `e48c3a5316`; the re-run gives **0 mismatches** (§11 concern 1). C677 (concern
  2, W5); pre-existing member-boundary gaps exposed by W2 (concern 3).

## 2. Runs

Commands from the repository root, output in the session scratchpad, corpus runs pinned to the P-cores (`cmd /c "start "" /affinity
FFFF /b /wait <exe> <args>"` through a wrapper script; the exit code is the one in `report.md`). Build:
`msbuild src\XSharpSyntax.slnx -restore -p:Configuration=Debug -p:Platform=AnyCPU` (exit 0, no change in
`XSharpCodeAnalysis\Generated`), rebuilt after each runner change of §5.

| Run | Command | Unsupported | Allowlisted | Mismatch | Baseline result | Exit | Wall |
|---|---|---:|---:|---:|---|---:|---:|
| stress | `XSharp.Syntax.Bench --stress 100000 --seed 11` (W2 specials, unpinned), at `150f0abab7` | | | | 1 mismatch (`ArrayBase.prg:190`, §11 concern 1) | 1 | |
| stress-fix1 | same, after the Task 3 fix `e48c3a5316` (`stress: 100000 edits (6029 chains), seed 11, mismatches 0`) | | | | **0 mismatches** | 0 | |
| self | `--self-check` | 0 | 0 | 0 | 0 differences | 0 | 165.5 s |
| w2 | (default, oracle on), runner of `f78c49f6fa` | 44,544 | 59,383 | 3,807 | M new 1,590, changed 47, fixed 864; A new 569, changed 8; unsupported +191/−859; V new 0, fixed 294 | 1 | 432.1 s |
| w2b | same, after the attribution changes of §5 (attributes retired, Q34 entry 82, Q16/Q19/Q32/Q34/Q38/Q39/Q40/Q41 rules) | 44,544 | 60,673 | 2,517 | M new 340, changed 7, fixed 904; A new 1,859, changed 8 | 1 | 434.7 s |
| w2c | same, plus entries 83–88, the Q39/Q32 split by the new side, Q24 on `baseTypeName`, cascade for END block tokens | 44,544 | 60,790 | 2,400 | M new 223, changed 7, fixed 904; A new 1,976, changed 8; unsupported +191/−859; V new 0, fixed 294 | 1 | 435.6 s |
| w2-update | `--update-baseline` | 44,544 | 60,790 | 2,400 | fixed entries, lowered counts and fixed V lines taken over | 1 | 429.8 s |
| acc-1…359 | `--files <f> --update-baseline --accept <f>`, one run per reviewed file (§6), unpinned | | | | each: new 0, changed 0, unsupported +0 after the update | 0 (all 359) | 0.3–11 s |
| **final-tn (evidence)** | (default, 16 threads) | 44,544 | 60,790 | 2,400 | all 0; A and V new/changed/fixed 0 | **0** | 452.7 s |
| final-t1 | `--threads 1` | 44,544 | 60,790 | 2,400 | all 0 | 0 | 620.3 s |

**Thread check** (plan Step 4): `jq -c '.diffs, .oracle' report.json` of final-tn and final-t1 are identical (MD5
`5f008a1b62e5b9ae0a9425fa46050507` for both), and `diff -rq` of the two `new\` folders is empty. Both runs: crashes old 0,
new 0, comparer 0, oracle 0.

(A first accept loop matched no files because the file list had CR line ends; it changed nothing, as `--files` runs only
touch their own files, and was repeated. The first pinned w2 start through `cmd` from PowerShell's background mode did not
start the runner; the runs in the table are the ones that ran.)

`baseline.tsv` after W2: 14,255 lines (header, 2,358 `F`, 2,400 `M` (W1 3,081), 6,602 `A` (4,626), 1,982 `U` (2,738; counts
sum to 44,544), 912 `V` (1,206)), UTF-8 without BOM, LF. `git diff --numstat`: 2,405 added, 2,160 removed.

## 3. Construct list

The plan's list (fresh run on `65bfb708a7`), diffs / files before and after (final-tn `unsupportedConstructs`):

| Construct | Task | Before | After | Result |
|---|---|---:|---:|---|
| attributes in MethodDeclaration | 1 | 15,288 / 146 | 7 / 1 | closed except `C677.prg:33` (concern 2) |
| attributes in FunctionDeclaration | 1 | 3,215 / 71 | 0 | closed |
| attributes in ClassDeclaration | 1 | 735 / 116 | 0 | closed |
| attributes in PropertyDeclaration | 1 | 645 / 28 | 0 | closed |
| attributes in ConstructorDeclaration | 1 | 369 / 21 | 7 / 1 | closed except `C677.prg:29` (concern 2) |
| attributes in Structure/Delegate/Enum/InterfaceDeclaration | 1 | 181 / 75 / 45 / 4 | 0 | closed |
| entity: attributes + attributes in file | 1 | 57 + 54 | 0 | closed (`C134.prg`'s attribute in front of `_DLL` stays inside the W3 `_DLL` skipped entity) |
| entity: PROPERTY (multi-line or indexed) | 3 | 3,545 / 196 | 0 | closed |
| unexpected 'PRIVATE'/'PROTECTED'/'INTERNAL'/'PUBLIC' in PropertyDeclaration | 3 | 96 / 12 / 7 / 1 | 0 | closed |
| unexpected ':' in PropertyDeclaration | 3 | 61 / 14 | 24 / 3 | AUTO initializers closed; the 24 are `global::System…` expressions inside the GET bodies of the three designer files (`Collations.Designer.prg`, `XPPCollations.Designer.prg`, VFP.UI `Resources.Designer.prg`), an expression gap the skipped property hid (W5) |
| unexpected ',' / 'VALUE' / 'INIT' in PropertyDeclaration | 3 | 44 / 11 / 8 | 0 | closed |
| entity: OPERATOR / DESTRUCTOR / EVENT | 4 | 750 / 41 / 29 | 0 | closed |
| unexpected 'SELF' in MethodDeclaration | 2 | 760 / 17 | 0 | closed |
| unexpected '<' in Function/MethodDeclaration | 2 | 191 / 138 | 0 | closed (W1 Ruling 10) |
| unexpected '.' in MethodDeclaration | 2 | 225 / 15 | 0 | closed |
| unexpected '=>' in Method/FunctionDeclaration | 2 | 45 / 1 | 0 | closed |
| unexpected 'INT'/'LOGIC'/'USUAL' in MethodDeclaration, 'USUAL' in FunctionDeclaration | 2 | 5 / 5 / 4, 6 | 2 / 0 / 0, 0 | closed; the 2 `'INT'` are C461 (W5, as planned) |
| unexpected '.' in FunctionDeclaration | 2 | 7 / 1 | 0 | closed |
| unexpected 'AS' in ConstructorDeclaration | 2 | 5 / 4 | 0 | closed (W1 Ruling 11) |
| unexpected '=>' in LocalDeclarationStatement (single-line part) / FieldDeclaration / ExpressionStatement | 5 | 44 / 6 / 2 | 0 / 0 / 1 | closed; what is left are block lambdas (Not in W2): LocalDeclarationStatement 56 / 2 (`CoreDb.prg`, `DbcSupport.prg`), ReturnStatement 12 / 2 (`CoreDb.prg`, `DbFunctions.prg`), ExpressionStatement 1 (`RuntimeStateTests.prg:119` `{ => ;`) |

**Not in W2** (now): block lambdas as above; `entity: END FUNCTION` 43 / 5 and `END PROCEDURE` 3 / 1 (plan 31: LOCAL
FUNCTION/PROCEDURE inside methods that the skipped attributes used to hide, W4); `entity: END CLASS` 15 / 3 (unchanged);
`unexpected '?' in PropertyDeclaration` 85 / 16 (plan 9: null-conditional `?:` inside the now-parsed accessor bodies, mostly
VFP.UI, W5); `unexpected ':' in MethodDeclaration` 10 / 2 and `'METHOD' in AccessDeclaration` 5 / 2 (unchanged, W5); C461 rows
(W5); the plan's "`… in ClassDeclaration` single-token rows" (W5, unchanged in kind): 14 rows, 36 diffs in 7 files —
`unexpected '1'` 5 / 1 (`R737`), `'CLASSFIELD'` 4 / 2 and `'EXPORTEDFIELD'` 4 / 2 (`C963`, `tester.prg`), `'FROM'` 3 / 1
(`R896`), `'CLASSVAR'` 2 / 1 (`R889`), `'ANOTHERVAR'`, `'FOO'`, `'INITCLASS'`, `'METHODCALL'`, `'SOMEVAR'` 2 / 1 each (`R885`),
`'LENGTH'`, `'LIST'`, `'NEXTID'`, `'RANDOM'` 2 / 1 each (`C667`) (final-tn `unsupportedConstructs`; files from the `U` lines of
`baseline.tsv`); DEFINE, GLOBAL, VOSTRUCT, UNION, _DLL (W3).

Unsupported in total: 70,458 → 44,544 (−25,914). Statement and expression constructs that sat inside skipped members are
visible now (`unsupported+` 191 counts, §6.3).

## 4. Mismatches by cause

### 4.1 Before and after

| Cause | Before W2 | After W2 | Fixed | New | Known re-attributed |
|---|---:|---:|---:|---:|---:|
| cascade | 1,089 | 1,331 | 32 | 151 | +123 |
| attributes | 1,208 | **0** | 750 | 0 | −458 |
| xsparser:Q3/Q12 | 147 | 477 | | 15 | +315 |
| unattributed | 333 | 235 | 61 | 1 | −38 |
| if-contains | 135 | 138 | | | +3 |
| member-kind | 64 | **0** | 57 | | −7 |
| xsparser:Q32 | – | 49 | | 18 | +31 |
| xsparser:Q26 | 24 | 37 | | 13 | |
| xsparser:Q22 | 28 | 30 | | | +2 |
| xsparser:Q24 | 18 | 23 | | 5 | |
| xsparser:Q16 | – | 18 | | 3 | +15 |
| xsparser:Q23 | 12 | 12 | | | |
| xsparser:Q19 | – | 9 | | 3 | +6 |
| if-region | 12 | 8 | 4 | | |
| xsparser:Q27 | 8 | 8 | | | |
| xsparser:Q38 | – | 6 | | 6 | |
| xsparser:Q40 | – | 6 | | 3 | +3 |
| xsparser:Q28 | 3 | 5 | | | +2 |
| xsparser:Q39 | – | 4 | | 4 | |
| xsparser:Q41 | – | 4 | | 1 | +3 |
| **Total** | **3,081** | **2,400** | **904** | **223** | 0 |

Joined on the identity (path, area, rule, key, field, by occurrence) against W1's `report.json` (`sp2-w1/report.json.gz`).
"Known re-attributed" is the net change of cause of entries in both baselines (the 7 changed entries keep their identity).
Transitions: attributes → Q3/Q12 315 (last methods of files whose SourceCode starts with an attribute), attributes → cascade
128, unattributed → Q32 31 (W1's Q32 class `DbRecord.prg`, plus `CdxBranchPage.prg` `binary`, `NtxOrderNavigate.prg`
`record`, `R768`/`R873` `nInt`), unattributed → Q16 15, attributes → unattributed 11 (`StringFunctions.prg` string
escaping 4, `SetDateCommandTests.prg` `isArray` 3, locals 4), member-kind → Q19 6 (`EpochYear`, `LastUpdate`), cascade →
if-contains 3, cascade → Q41 2 (C653), unattributed → Q40 2, attributes → Q22 2, attributes → Q40 1, attributes → Q28 1,
unattributed → Q28 1, member-kind → Q41 1 (C660). 39 of the "fixed" `attributes` entries and 1 `if-region` entry are not
gone but frozen as `A` lines by entry 82 (Q34).

### 4.2 What is left (the push-gate view)

Gate A (spec §2.1) wants only `xsparser:*` causes. After W2, 688 of 2,400 `M` lines carry one (W1: 240 of 3,081); the
others:

- **cascade 1,331**: 1,155 of them in four test files with LOCAL FUNCTION/PROCEDURE inside methods (`DbfCdxTests.prg` 761,
  `DbfTests.prg` 199, `ArrayTests.prg` 135, VO `MiscTests.prg` 60; the class ends early, W4); FoxPro `PUBLIC`/`PRIVATE`
  memvar statements that XsParser takes as fields (`CursorToXmlTests.prg` 29, `CopyToTests.prg` 16, `OtherTests.prg`, W4);
  C461 Q29 nesting 20; the W1 classes (end running over an unsupported successor).
- **unattributed 235**: the W1/R2 residue (local-level shapes, `SET` blocks, string escaping in local expressions, `C667`,
  `R737`, `CommandTests.prg`/`SetDateCommandTests.prg` UDC forms) and `C431` (UDC `GETSET` property, 1 new).
- **if-contains 138, if-region 8**: Q20/Q21 shapes of W0.
- **attributes 0, member-kind 0, enum 0.**

## 5. Runner changes

### 5.1 Retired and narrowed rules

- The two `attributes` rules of R2/W1 (an old SourceCode starting with `[` and its anchorless Extra twin; an old entity with
  `customAttributes`) are removed: attribute lists are nodes since Task 1, so these diffs now reach the quirk rules
  (Ruling W2-T6-1). The 458 known entries re-attributed by this are listed in §4.1.
- `member-kind` keeps only members of VOSTRUCT/UNION types (W3). `Event`, `Operator`, `Destructor` and multi-line
  `Property` left the rule (ledger item for Task 6; Ruling W2-T6-3). What was left of the 64 W1 lines: 57 fixed by Tasks 3/4,
  6 now Q19 (continuation form, §5.2), 1 now Q41.

### 5.2 New causes (`CauseAttributor.cs`)

Rule order now: **Q41/Q38 pairs** → `cascade` → **Q34** → `if-region` → Q26 → Q3/Q12 → Q14a → Q4 → Q13 → unnamed-local → Set(
→ Q17 → Q19 (delta −2, `lineEndBeforeNextXmlDoc`, **or `onlyTriviaBeforeNextXmlDoc` with the new end inside that gap**) → Q5
→ type-text Q22/Q23/Q24/Q27/Q28 (**Q24 also on `baseTypeName`**) → **Q39/Q32** → **Q40** → **Q16** → `enum` → `cascade` (span end
**or END block tokens** of an entity whose next old entity is Missing) → `if-contains` → `member-kind` → `unattributed`.

| Cause | Rule |
|---|---|
| Q41 | an Entities Missing/Extra pair whose keys are equal ignoring case (the partial-class part's own spelling vs XsParser's first-part spelling), and the Locals Missing/Extra of their owners; before `cascade`, which would take the pair (the Missing entity has a new partner at its start) |
| Q38 | an Entities Missing/Extra pair of the same parent and kind whose Missing name N has no `<` and whose Extra name starts with `N<` and has `>.` (`IEnumerable` vs `IEnumerable<T>.GetEnumerator`), and the locals of their owners |
| Q34 | a `customAttributes` diff whose Old is New plus leading trivia (blanks, comments, `///`, `/* */`, `#` lines) |
| Q19 | `onlyTriviaBeforeNextXmlDoc` (cause-only predicate): only blanks, line breaks, `;` and comments between the old stop and the next entity, which has XML doc; and the new end lies in that gap (`State.prg` `GetValue`/`EpochYear`, `DbfHeader.prg` `LastUpdate`: a line ending in ` ;` continued into a blank line) |
| Q39 / Q32 | the old entity has a nameless parameter at index k; a `typeName`/`sourceCode` diff or a `parameters[j].*` diff with j ≥ k. Q39 when the new parameter k has no name either (`...`), Q32 otherwise (a keyword name: `record`, `binary`, `nInt`). Both give the old parameter a backwards span, so the span cannot tell them apart (Ruling W2-T6-5) |
| Q40 | a `constraints` diff whose Old is New plus trailing blanks |
| Q16 | a Locals `expression` diff cut at a comma behind `<`/`>` (New starts with Old, the rest starts with `,`) or swallowing the AS clause (Old starts with New, the rest starts with `AS `); the local's span and type diffs adopt it |

Tests (written with the code, green on the first run; red not recorded separately, as in W1): `CauseAttributorTests`
`Attribute_AttributedEntities_ReachTheQuirkRules` and `Attribute_InlineCustomAttributes_NoLongerAttributes` (replace the three
`attributes` tests), `Attribute_MemberKinds_OnlyVoStructAndUnionMembers` (was `…_AreMemberKind`; events, operators,
destructors and multi-line properties now give `unattributed`), `Attribute_CustomAttributesWithLeadingTrivia_IsQ34`,
`Attribute_PartialClassPartSpelledDifferently_IsQ41`, `Attribute_GenericExplicitInterfaceName_IsQ38`,
`Attribute_NamelessParameter_IsQ39OrQ32`, `Attribute_ConstraintTrailingBlank_IsQ40`,
`Attribute_LocalExpressionCutAtComparison_IsQ16`, `Attribute_EndBeforeContinuationAndNextXmlDoc_IsQ19`, plus asserts in
`Attribute_TypeTextQuirks` (Q24 `baseTypeName`) and `Attribute_EndRunsOverMissingSuccessor_IsCascade` (END block tokens);
`OldFactsTests` `Fact_OldCustomAttributesWithTrivia`, `Fact_OnlyTriviaBeforeNextXmlDoc` and the name/allowlistable tables.
README updated (predicates, causes, entries 82–88).

### 5.3 New allowlist entries: matches X, confirmed Y

New allowlistable predicate (`OldFacts.cs`, inserted after `lineEndBeforeNextXmlDoc`; `IsAllowlistable` widened by one):
`oldCustomAttributesWithTrivia` — the old entity's `customAttributes`, without leading white space, is not empty and does not
start with `[`.

Entries 82–88 are appended (indexes 0–81 unchanged). Confirmation formulas in `phase1-evidence/sp2-w2/when-entries-harness.py`
(`python -I when-entries-harness.py <run-dir> <repo-root>`, over a run's `report.json`, old dumps and the source; it does not
use the runner's predicates; output `when-entries-confirmed.txt`):

- Q34 (82): the new value (the attribute lists only) is a proper suffix of the old value, and the old prefix is only blanks,
  line breaks, comments (`//`, `///`, `/* */`) and `#` lines, with at least one comment or directive (XsParser's
  `TokensAsString(aAttribs)` includes the first `[`'s leading trivia). The predicate only looks at the old value's first
  character; the formula checks the whole old and new values.
- Q3/Q12 (83–88): old `span.stop` ≥ the offset of the last non-blank character of the file (R2 §6.2). A Destructor entry was
  not added: `BitmapObject.prg` (old end at an `#endif` of a disabled region) is not confirmed by the formula, so both
  destructor elements stay `M` (Ruling W2-T6-4).

| Entries | Quirk | Area, kind, field | `when` | X | Y |
|---|---|---|---|---:|---:|
| 82 | Q34 | Entities (any kind) `customAttributes` | `oldCustomAttributesWithTrivia` | 1,290 (Function 478, Method 302, Operator 206, Class 139, Property 80, Structure 29, Constructor 25, Field 24, Enum 6, Interface 1) | all |
| 83, 84, 85 | Q3/Q12 (Q14b) | Entities Attribute `span.stop` / `endLine` / `endColumn` | `oldIsLastEntity` | 37 each (the `[assembly: …]` line at the end of 37 AssemblyInfo-type files) | all |
| 86, 87, 88 | Q3/Q12 | Entities Event `span.stop` / `endLine` / `endColumn` | `oldIsLastEntity` | 2 each (`C049`, `C123`) | all |
| **82–88** | | | | **1,407** | **1,407** |

The W1 harness re-run on the final run confirms the W1 entries 69–81 including their new matches: X 658, Y 658 (W1: 533; new
Q5 delegates and Q19 properties of now-parsed members).

## 6. Accepted entries

Every new, changed and unsupported+ entry of w2c was reviewed against the source (classes below); each of the 359 files was
then accepted alone. The per-file list with its entries and reasons is `phase1-evidence/sp2-w2/accepted-files.tsv`.

### 6.1 Frozen `A` lines (1,976 new, 8 changed)

| Class | Entries | Reason |
|---|---:|---|
| Q34 (82) | 1,290 | §5.3: customAttributes with doc comments / comments / `#region` lines in front (Task 1's smoke run class, now on every attributed entity) |
| Q17 (67, 68) | 296 | locals of now-parsed properties and operators in classes with a long attribute/class prefix (formula entries) |
| Q4 (58–60) | 133 | last member before the next entity, now parsed (properties, operators, events, constructors, methods); every new end is at or below the old one except `Usual.prg` `IMPLICIT|22`, whose old end is its header line (it also meets Q14a, entry 36 takes its endLine) |
| Q3/Q12 (Attribute 83–85, Event 86–88) | 117 | §5.3 |
| Q19 (77, 78) | 96 | properties followed by a documented entity (W1 harness: confirmed) |
| Q5 (74–76) | 29 | one-line delegates before the next type, now matched (W1 harness: confirmed) |
| Q3/Q12 (46–57) 9, Q14a (33–42) 5, unnamed-local (64) 1 | 15 | last property/function of a file; members before a pseudo-entity (the new end lies past the old header range, as Q14a expects, e.g. `Misc.prg` `GetBValue`); the unnamed local of the Q16 split in `OptionGroup.prg` |
| **changed** Q4 | 8 | `R780`, `R781`, `CdxBranchPage.prg` `ToString`, `Array.prg` `Compare`: expression-bodied methods; the new end now includes `=> expr` (Task 2), old unchanged |

### 6.2 New and changed `M` lines (223 new, 7 changed)

| Class | Entries | Reason |
|---|---:|---|
| cascade | 151 | LOCAL FUNCTION/PROCEDURE inside methods ends the class early (`DbfCdxTests.prg` 72, `ArrayTests.prg` 23, `DbfTests.prg` 19, `MiscTests.prg` 7 Missing methods, W4); FoxPro `PUBLIC`/`PRIVATE` memvar statements are fields for XsParser (`CursorToXmlTests.prg` 9, `CopyToTests.prg` 8, `OtherTests.prg` 3; W4); bodies running over field lines (`C317.prg` and `TestDBF.prg` over `STATIC PRIVATE` fields, the W1 class; `Win32.prg` `OutputDebugString` over `PUBLIC CONST` fields, concern 3) — all previously hidden behind attributes |
| xsparser:Q32 | 18 | `IRddSortWriter.WriteSorted(…, record AS SortRecord)` in `CdxTagCreate.prg`, `DBF.prg`, `NtxOrderCreate.prg` |
| xsparser:Q3/Q12 | 15 | last methods (`DbCurrency.prg`/`DbFloat.prg` `IConvertible.ToUInt64`, `ExtensionMethods.prg` `Max`) and destructors (`C045`, `BitmapObject.prg`); Method and Destructor kinds stay `M` (§5.3) |
| xsparser:Q26 | 13 | `ACEStructures.prg`: structures after a FUNCTION inside BEGIN NAMESPACE have no namespace in XsParser |
| xsparser:Q38 | 6 | `ArrayBase.prg:88`, `PropertyContainer.prg:197` (with their locals) |
| xsparser:Q24 | 5 | `Value` locals of the designer files' `Culture` properties inherit `global` (3, Task 3 concern 5); `C514.prg` `INHERIT GLOBAL::…` base type and sourceCode (2) |
| xsparser:Q39 | 4 | `C219.prg` `TestFunc(n AS INT, ...)` |
| xsparser:Q40 | 3 new + 3 changed | `C862.prg` `Dummy1`, `DbcSupport.prg` `FindObject`, `Usual.prg` `Empty`; changed: `C131`, `C862` `Dummy2`, `DbfColumn.prg` (their W1 values were other shapes of the then-unparsed generic methods) |
| xsparser:Q19 | 3 | `State.prg` `GetValue` (line ending in `;`, §5.2) |
| xsparser:Q16 | 3 | `OptionGroup.prg:145` `sizeH` inside a GET body (Task 3) |
| xsparser:Q41 | 1 | `C660.prg` `TESTCLASS|Destructor` |
| changed xsparser:Q28 | 2 | `C131`, `DbfColumn.prg` sourceCode ending before `NEW()` |
| changed xsparser:Q3/Q12 | 2 | `C911` expression-bodied last method: the new end now includes `=> 1` |
| unattributed | 1 | `C431.prg:31` `PROPERTY testprop2 AS INT GETSET _n2`: `GETSET` is a UDC; XsParser opens an unclosed Property block, the new side has a single-line property with an `unexpected 'GETSET'` U line (UDC handling, W5) |

Confirmed in this run (ledger carry items): the `TestDBF.prg` constructor `AS VOID` `M` line (W1 Ruling 11) and the
`Functions/Array.prg` expression-bodied `Compare` sourceCode (W1 §6.2), as well as `R780`/`R781`/`C911` sourceCode, are
**fixed**.

### 6.3 Unsupported+ (191 counts in 128 files) and V (0)

Statement and expression constructs inside members that were skipped as a whole before: `THROW` 33, `unexpected 'VAR' in
IfStatement` 28, `SWITCH` 23, `TRY` 22, `unexpected '?' in PropertyDeclaration` 13, `command` 7, `'?' in ReturnStatement` 6,
`'AS' in ForStatement` 4, `QMARK` 4, `':' in PropertyDeclaration` 3 (`global::`), `':' in LocalDeclarationStatement` 3,
`entity: END FUNCTION` 3 / `END PROCEDURE` 1 (LOCAL FUNCTION/PROCEDURE), and 1–3 counts of other statement tokens (all W4/W5);
`unexpected 'GETSET' in PropertyDeclaration` 1 (`C431`). No new or changed `V` line, so the oracle allowlist stays empty.

## 7. Oracle start set

final-tn, 2,358 files:

| ANTLR | New parser | Files (W1) |
|---|---|---:|
| ok | ok | 1,329 (1,035) |
| ok | error | 897 (1,191) |
| error | ok | 15 (15) |
| error | error | 117 (117) |

Disagreements 912 = `V` lines; allowlisted 0. First-error ordinals of the 117 error/error files: equal 65, different 52
(W1 50 / 67).

### 7.1 By the new parser's first diagnostic (897 "ANTLR ok, new error")

From `report.json` `newFirstDiagnostic`, grouped by entity keyword behind modifiers (XS9002), token (XS1073) or message
(XS1003); full list in `oracle-first-diagnostic.txt`:

| First diagnostic | Files (W1) | Wave |
|---|---:|---|
| XS1003 `'identifier' expected` | 306 (190) | W4/W5 (statements and expressions, now reached inside members) |
| XS9002 entity `DEFINE` | 133 (126) | W3 |
| XS1073 unexpected `VAR` | 116 (61) | W4 |
| XS9002 entity `VOSTRUCT` (+ `UNION` 1) | 95 (94) | W3 |
| XS9002 entity `GLOBAL` (+ `STATICGLOBAL` 1) | 81 (82) | W3 |
| XS1003 `')' expected` | 48 (28) | W5 |
| XS9002 entity `_DLL` (incl. `C134.prg`'s attribute line in front of `_DLL`) | 33 (30) | W3 |
| XS1073 unexpected `{` | 16 (7) | W4/W5 |
| XS1003 `'TO' expected` | 15 (10) | W4 |
| XS1073 unexpected `?` | 11 (4) | W5 |
| the rest, 1–4 files each (`_INIT3`, `INIT3`, `MEMVAR`, `STATIC`, `CONST`, `'}' expected`, …) | 43 | W3–W5 |
| **Total** | **897** | |

W1's W2 rows are gone: XS1073 `[` (298 files), XS9002 `PROPERTY` (104), `[assembly: …]` lines (39), `DESTRUCTOR` / `EVENT` /
`OPERATOR` (20 / 10 / 5), XS1073 `<` (6). Several later-wave rows grew because files whose first error was a W2 construct now
fail at the next one.

### 7.2 "ANTLR error, new ok" (15)

Unchanged (W0's 14 memvar files plus `R868.prg`; oracle options and `HasMemVars` in W4).

## 8. Quirks, node shapes, goldens and fixtures

### 8.1 New quirks (catalogue R1 appendix B, R2 §8, W0 §4.1, W1 §8.1)

| Quirk | Description | Source | Evidence | Decision |
|---|---|---|---|---|
| **Q34** | CustomAttributes includes the leading trivia of the first `[` (doc comments, comments, `#region` lines); generalises Q7 (doc comments) | XsParser `TokensAsString(aAttribs)` | goldens `attributes`, `vo_attributes`, `xmldoc_attributes`; corpus 1,290 diffs in 207 files | `when` entry 82 (`oldCustomAttributesWithTrivia`), cause `xsparser:Q34`; fixture entries |
| **Q35** | Type-parameter text is `TokensAsString(attrs)` + name: `[Foo]T` | `ParseTypeParameters` | golden `attributes` (`CLASS Attributed<[Foo] T>`) | fixture entry; no corpus occurrence |
| **Q36** | A VO class without END CLASS whose header has a continued attribute line keeps its header range (the post loop extends only one-line types) | XsParser.prg:373, :414 | golden `vo_attributes`; experiment in Task 1 | fixture entries; no corpus line identified |
| **Q37** | A type's last member followed by an attribute line above END CLASS ends at that line's `]` (Q11) | XsParser Q11 path | golden `attributes` (`METHOD Other`) | fixture entries; no corpus line identified |
| **Q38** | A generic explicit interface name is cut at `<` (`ParseQualifiedName`): the method is named `IEnumerable` and loses its signature | `ParseSignature` | golden `member_signatures`; corpus `ArrayBase.prg:88`, `PropertyContainer.prg:197` (6 `M`) | cause `xsparser:Q38` (pair rule) |
| **Q39** | Varargs `...`: a nameless parameter with a backwards span, ParamType 0; `...`/`)` not consumed, so the AS type is lost and SourceCode ends at the comma | `ParseParameterList` | golden `member_signatures`; corpus `C219.prg` (4 `M`) | cause `xsparser:Q39` |
| **Q40** | Member constraints keep a trailing blank per part (types are trimmed) | `ParseTypeParameterConstraints` | golden `member_signatures`; corpus 6 `M` | not reproduced (Task 2 ruling); cause `xsparser:Q40` |
| **Q41** | XsParser merges partial class parts case-insensitively and files a later part's members under the first part's spelling (`TestClass|Destructor` for `PARTIAL CLASS TESTCLASS`); the adapter keeps each part's spelling (R18) | XsParser type list (case-insensitive part merge) | corpus `C653.prg` (2 `M`, already in the baseline since R1) and `C660.prg` (2 `M`) | cause `xsparser:Q41` (pair rule, before `cascade`) |
| **Q42** | A property or accessor closed by a lone `END` has no END line: XsParser.IsEndOfEntity ignores a lone END, so the property has no END in BlockTokens (it ends like one without END line, at the next entity) and the accessor block gets no END child; XSharp.g4 allows the lone END (473 `END Key2=GET?`, 414 `END PROPERTY?`) | XsParser.IsEndOfEntity | `EntityBuilder.cs` `AddProperty` (~:616, only `END PROPERTY` is taken as the END line) and the `AccessorDeclarationSyntax` case of `BlockBuilder.cs` (only END + the accessor's keyword adds a child); the adapter currently **reproduces** it | final-review ruling (supersedes the "no quirk" part of Ruling T3-1); the adapter stops reproducing it in W3 with a fixture-allowlist entry (R18) |

Existing quirks newly attributed: Q32 (49 `M`, W1 left it `unattributed`), Q16 (18 `M`, including the property-body local
`sizeH`), Q19 in its continuation form (9 `M`), Q24 on `Value` locals and on `baseTypeName` (5 new), Q3/Q12 (Q14b) for the
Attribute pseudo-entity and for events (117 `A`), Q26 for the ACEStructures namespace (13).

### 8.2 Node shapes (Global Constraints list)

- Task 1: `AttributeList` (1030: OpenBracketToken, Target?, Attributes, CloseBracketToken), `AttributeTargetSpecifier` (1031),
  `Attribute` (1032: Name, ArgumentList?), `AttributeArgumentList` (1033), `AttributeArgument` (1034: Name?, AssignToken?,
  Expression), `GlobalAttributeDeclaration : MemberDeclarationSyntax` (1035: AttributeList, Eos). `AttributeLists` is the first
  field of FunctionDeclaration, TypeDeclaration (**17 slots**, generator `GetSlotCount`; Task 1's report said 18), EnumDeclaration,
  EnumMemberDeclaration, DelegateDeclaration, MethodDeclaration, ConstructorDeclaration, PropertyDeclaration, FieldDeclaration,
  Parameter, TypeParameter (and of the Task 3/4 nodes).
- Task 2: `ExplicitInterfaceSpecifier` (1036: Name, DotToken), `ArrowExpressionClause` (1037: ArrowToken, Expression).
  `FunctionDeclaration` (14 slots): AttributeLists, Modifiers, Keyword, Identifier, TypeParameterList?, ParameterList?, AsKeyword?,
  ReturnType?, ConstraintClauses, CallingConvention?, ExpressionBody?, Eos, Body, End?. `MethodDeclaration` (17 slots):
  AttributeLists, Modifiers, Keyword, ExplicitInterface?, Identifier, TypeParameterList?, ParameterList?, AsKeyword?, ReturnType?,
  ConstraintClauses, CallingConvention?, ExpressionBody?, ClassKeyword?, ClassName?, Eos, Body, End? (Rulings P2, P3).
  `ConstructorDeclaration` (13 slots): AttributeLists, Modifiers, ConstructorKeyword, ParameterList?, AsKeyword?, VoidKeyword?,
  CallingConvention?, ClassKeyword?, ClassName?, ExpressionBody?, Eos, Body, End?. `Parameter` (8 slots): AttributeLists,
  SelfKeyword?, Identifier (or the ELLIPSIS token), AssignToken?, DefaultValue?, AsKeyword?, ConstKeyword?, Type?.
- Task 3: abstract `BaseParameterListSyntax` (Parameters); `ParameterList` (1012) derives from it; `BracketedParameterList`
  (1038); `AccessorDeclaration` (1039–1043 Get/Set/Init/Add/Remove, 8 slots: AttributeLists, Modifiers, Keyword, Expressions,
  ExpressionBody?, Eos?, Body?, End?); `PropertyDeclaration` (1009, 15 slots): AttributeLists, Modifiers, PropertyKeyword,
  ExplicitInterface?, Identifier, ParameterList? (BaseParameterListSyntax), AsKeyword?, Type?, AutoKeyword?, LineAccessors,
  AssignToken?, Initializer?, Eos, Accessors, End?. The forked generator no longer emits abstract `With*Core`/`Add*Core` for an
  abstract node with fields (`src/Compiler/src/Tools`, Task 3 ruling).
- Task 4: `EventDeclaration` (1044, 11 slots), `OperatorDeclaration` (one node, kinds `OperatorDeclaration` /
  `ConversionOperatorDeclaration` 1045/1046, **12 slots**: AttributeLists, Modifiers, OperatorKeyword, OperatorToken,
  SecondGreaterThanToken?, ParameterList, AsKeyword?, ReturnType?, ExpressionBody?, Eos, Body, End?; Syntax.xml and the generated
  `SlotCount = 12`), `DestructorDeclaration` (1047, 11 slots); no existing node changed.
- Task 5: `CodeblockExpression` (1212) gains `ArrowToken?` after `ClosePipeToken`; `LambdaExpression` (1216: OpenBraceToken,
  Parameters, ArrowToken, Body?, CloseBraceToken), `LambdaParameter` (1217: Identifier, AsKeyword?, Type?).

Hand-written factory calls, `XsIncrementalParser.WithMembers`, `TreeDump.Shape` and `TestTrees` were updated in the tasks that
changed the nodes.

### 8.3 Goldens and fixtures

No existing IDE golden changed in W2: every regeneration (Tasks 1–4) rewrote all goldens and the committed ones came out
byte-identical. New fixtures with goldens: `attributes.prg`, `vo_attributes.prg` (T1), `member_signatures.prg` (T2),
`properties.prg` (T3), `events_operators.prg` (T4); Task 5 added none (no fixture contains a lambda; Task 5 concern 4).
`fixture-allowlist.json` 184 → 273 (+89: T1 33, T2 30, T3 6, T4 20; quirk entries Q34 5, Q35 1, Q36 3, Q37 3, Q38 4, Q39 10,
Q40 2, the rest existing Q3/Q4/Q5/Q14a/Q28). `expected-unsupported.json`: entries for the five new fixtures (all empty); the 7
`xmldoc_attributes` entries were deleted in Task 1. No fixture or golden change in this task.

## 9. Cost

Release builds, `XSharp.Syntax.Bench.exe --all --net48 --seed 4711`, pinned to the P-cores, the two runs one after the other with
nothing else running. Before: a scratch worktree at `65bfb708a7` in the session scratchpad (W1 §9 procedure: the bootstrap
compiler `Artifacts\bin\csc` copied in, the old-side DLLs `XSharp.VSParser`/`XSharp.CodeModel` copied from this branch's
`Artifacts\Shared\Release`, since XsParser is unchanged), removed afterwards. After: `f78c49f6fa` plus the Task 6 working tree
(runner and stress specials only; the parser is that of `f78c49f6fa`). Evidence `bench-before.json`, `bench-after.json`.

| Measurement | Before W2 (`65bfb708a7`) | After W2 (`f78c49f6fa`) |
|---|---:|---:|
| **net48 incremental p95 with `GetParseDiagnostics`, aggregate (Gate 0, limit 10 ms)** | 4.696 | **4.934** |
| net48 `WithChangedText` p50 / p95 | 0.170 / 2.205 | 0.170 / 2.223 |
| net48 edits over 10 ms (with diagnostics) of 2,000 | 53 | 57 |
| net48 per document, with diagnostics p95: concat-core / concat-vo | 3.916 / 7.801 | 3.024 / 8.548 |
| net9 per document (`incremental.perDocument`), p95 / with diagnostics: Core 10k | 1.084 / 6.241 | 1.724 / 6.601 |
| net9 per document, p95 / with diagnostics: **VO 10k** (reported only) | 0.472 / 14.890 | 0.493 / **3.713** |
| net9 real-corpus 10k aggregate p95 / with diagnostics | 1.043 / 8.741 | 1.272 / 5.110 |
| **full parse new parser, net48 (ms)** | 3,436 | **3,208** |
| **lex + XsParser, net48, same run (ms)** | 10,711 | **10,038** |
| full parse new parser, net9 BenchmarkDotNet (ms) | 1,934 | 1,796 |
| ANTLR + transform, net9 (ms) | 74,253 | 71,977 |
| `codeAnalysisLoadMs` | 310.9 | 217.6 |
| net9 fallbackShare (largest files) | 0.007 | 0.007 |
| bench runtime (s) | 2,185 | 2,160 |

**Gate 0** (spec §2.1 item 3): incremental p95 4.93 ms < 10 ms; full parse 3,208 ms ≤ lex + XsParser 10,038 ms. **Pass.** The
VO 10k document with diagnostics on net9 drops from 14.89 ms to 3.71 ms: the skipped multi-line properties and attributed
members of the concatenated VO document no longer produce diagnostics on every reparse. The before value of the same
measurement in W1 (§9) was 13.48 ms on `a619fda452`; the run-to-run spread of the net48 aggregate (W1 after 4.36, here before
4.70 on nearly the same parser) is about 0.3 ms, so the +0.24 ms of the aggregate is within it.

In both runs `XsParserBaseline` reports one failed file for the lex + XsParser pass (`C431.prg`, NullReferenceException in
XsParser, as in W1); it is left out of both runs alike.

**Outcomes** (net48 keystroke runs, 2,000 edits): identical before and after (IncrementalMember 1,667, IncrementalMemberRange 214,
Incremental 78, IncrementalRange 22, PreprocessorTrivia 18, NoContainingEntity 1).

## 10. Known gaps and deliberate deviations

- Accessor attributes and modifiers, lone `END` for accessors/properties/events: the adapter follows XsParser's block output
  (Task 3 ruling); for the lone END this reproduces quirk Q42 (§8.1), which W3 stops. A lone END of an opaque block (BEGIN
  SEQUENCE, TRY, SWITCH, BEGIN LOCK, BEGIN USING/…, WITH) inside an accessor body would end the accessor early (W4 ruling). **Corpus check**: no property or event ends early in the final run
  (every Property/Event `span.endLine` diff with New < Old is an allowlisted Q3/Q4 end or an `if-contains`/`#ifdef` shape;
  no entity-level skipped construct lies inside an old property or event), so no file is affected.
- Comma-separated lambda bodies and REF/OUT/IN/PARAMS lambda parameters stay diagnostics (Task 5 ruling); block lambdas are W4.
- P4: `OPERATOR + >(…)` is a diagnostic (only GT GT is shift-right).
- Q40 is not reproduced (Task 2 ruling).
- A missing operator token reports "PLUS expected" (deferred minor).
- VO `[ParamArray]` / `[CallerMemberName]` after `(` (BRACKETED_STRING_CONST) is not an attribute list (concern 2).
- **Missing END lines give no diagnostic.** A multi-line accessor without its END line, a multi-line property without END
  PROPERTY and an event without END EVENT are accepted silently in both modes (Ide and Compiler), although XSharp.g4 requires the
  END (472–473 propertyAccessor `END Key2=GET?`, 414 `END PROPERTY?`, 356 eventAccessor `END ADD?`, 328 `END EVENT?`; only the
  keyword after END is optional). This is the VO style the plan mandates (Task 3 interface, Review Focus 2: the property ends at
  the next member or at END CLASS). It is a C1 (oracle) divergence by construction; the corpus has no occurrence (0 new `V`
  lines). W5 decides between a Compiler-mode diagnostic and an oracle-allowlist reason, together with the zero-accessor property
  and the mismatched accessor END keyword (`END SET` closing a GET), which have no diagnostic either (final-review ruling, §12).
- **Property vs event header without accessors.** `ParseProperty` takes END PROPERTY even after 0 accessors (`PROPERTY P AS INT`,
  END PROPERTY); `ParseEvent` takes END EVENT only after at least one accessor. Deliberate: g4 has a single-line event
  alternative (a header-only event is complete) but no header-only property. A comment at both places states it.

## 11. Concerns and open follow-ups

1. **Stress mismatch (Task 3 defect, fixed in `e48c3a5316`).** `XSharp.Syntax.Bench --stress 100000 --seed 11` with the W2
   specials at `150f0abab7`: `mismatches 1`. `src/Runtime/XSharp.RT/Types/ArrayBase.prg:190`, chain step 1: step 0 typed ` ;`
   behind `GET` of the multi-line `PUBLIC PROPERTY SELF[index AS INT, index2 AS INT] AS USUAL` (character offset 7019, the end of
   `GET`; a line continuation, so `GET` is no accessor line and the incremental tree had the property header-only plus a skipped
   member), step 1 typed `ENUM ` behind the `;` at offset 7021 (the runner's `change [7021,7021) 'ENUM '`; `GET ;ENUM `: now `;`
   separates statements, `GET` is an accessor line). The Task 6 notes' "offset 7021" is that step-1 change; both offsets were
   checked against the source (BOM-stripped text: `GET` ends at 7019). Outcome `IncrementalMember`: only the edited skipped
   member was reparsed, while a full parse attaches the GET line to the property (PropertyDeclaration 1,675 wide vs 152 +
   SkippedEntity 1,505). **Cause and fix** (Task 3 fix round 1, `e48c3a5316`): the shortcut in
   `XsIncrementalParser.CompareEntityStart` assumed the previous member's first lines unchanged when the edit starts behind the
   new first lines; but whether a `;` is an EOS or a continuation depends on the text after it, so the shortcut now requires the
   new first lines to end with a line-ending EOS; otherwise the old first lines are compared, giving `EntityStartChanged` and a
   reparse of the property together with the edited member. Test `IncrementalTests.Edit_BehindContinuationFlipsAccessorLine_EqualsFullParse`
   (5 cases: PROPERTY in a class, EVENT/ADD, top-level PROPERTY; insert and reverse delete). Re-run:
   `stress: 100000 edits (6029 chains), seed 11, mismatches 0`. The fix is incremental-only: full-parse output, the corpus run
   and `baseline.tsv` are unchanged, so no file had to be re-accepted.
2. **C677 (Task 1 scope, needs a ruling).** `src/CompilerTests/Applications/C677/Prg/C677.prg:29` and `:33`
   `CONSTRUCTOR([ParamArray] s AS STRING[])` in a VO-dialect file: VO lexes `[ParamArray]` after `(` as BRACKETED_STRING_CONST;
   XSharp.g4:570 accepts `attributeBlock: … | String=BRACKETED_STRING_CONST`, so ANTLR is ok while the new parser reports a
   missing parameter name (pre-existing V line; 14 U diffs left in the two `attributes in …` rows). Task 1's brief excluded the
   string form; ANTLR shows it is valid. Ruled: W5 (parameter attribute as a bracketed string; §12).
3. **Pre-existing member-boundary gaps exposed by W2** (not W2 task errors; accepted as `cascade`): `XSharp.Core/Functions/Win32.prg:22`
   the EXTERN method `OutputDebugString` (no body) takes the following `PUBLIC CONST x := … AS INT` field lines as its body
   (`IsAtMemberBoundary(inBody)` does not stop at a CONST field line); `C317.prg:17` and `TestDBF.prg:742` bodies run over
   `STATIC PRIVATE` field lines (the W1 §6.2 class). Ruled: they stay accepted `cascade` lines; the field-modifier forms are
   W3/W5 (§12).
4. Gate 0 passes (§9). The VO 10k per-document p95 with diagnostics is below 10 ms now (3.71 ms, net9); it stays a reported-only number (user decision 2026-10-16).
5. The remaining non-quirk causes (§4.2) belong to W3–W5; `cascade` is dominated by LOCAL FUNCTION files (W4).

## 12. Rulings

Every `Ruling:` line of the ledger (`.superpowers/sdd/2026-10-17-parser-phase1-sp2-w2/progress.md`), verbatim and in ledger
order (29 lines), each with its cost if wrong; a status note follows where a later ruling or task changed it. F-5 is not
in the ledger: it closes the review gap for `':' in PropertyDeclaration` (no ledger ruling covers it) and is written in the
same form for the controller to adopt.

**Pre-flight**

- **P1** — Ruling P1: Task 1 does not model accessor attributes; `SkipAccessorAttributes`/today's skipped-token behaviour stays until Task 3, which gives AccessorDeclarationSyntax its AttributeLists — no node exists in T1 to carry them — cost if wrong: none beyond Task 3 doing it (the plan already lists it there).
- **P2** — Ruling P2: MethodDeclarationSyntax.ExpressionBody goes after CallingConvention and BEFORE ClassKeyword/ClassName (XSharp.g4 192: `signature` incl. `=> expr`, then `CLASS id`); slot order must equal token order for the round trip — cost if wrong: a slot move in one node plus a golden tree-dump update.
- **P3** — Ruling P3: FunctionDeclarationSyntax/MethodDeclarationSyntax.ConstraintClauses go between ReturnType and CallingConvention (g4 93 signature order) — cost if wrong: a slot move.
- **P4** — Ruling P4: OPERATOR accepts a single RSHIFT/LSHIFT token as OperatorToken as well as GT GT (g4 overloadedOps lists RSHIFT); SecondGreaterThanToken only for the GT GT form — cost if wrong: an extra accepted form in invalid code only.
- **P5** — Ruling P5: CodeblockExpressionSyntax.ArrowToken also covers the `{|| => x}` form whether lexed as two PIPE or one OR token, following how ParseCodeblock lexes `||` today — cost if wrong: one form stays a diagnostic.

**Tasks 2–5**

- **T2-1** — Ruling: Q40 trailing blank in member constraint text is not reproduced; the adapter keeps ConstraintText as for types — R18 (follow XsParser, never reproduce its quirks) and the brief says reuse ConstraintText — cost if wrong: some corpus M lines stay until a cause rule or a when-entry covers them in Task 6
- **T2-2** — Ruling: Task 6 adds CauseAttributor rules (with tests) for Q38–Q40 if their corpus lines appear as unattributed/cascade — spec §4.2 quirk causes — cost if wrong: Gate A residue named later in W5 *Status: Done in Task 6: causes `xsparser:Q38`, `xsparser:Q39`, `xsparser:Q40` (§5.2).*
- **T3-1** — Ruling: a lone END closes an accessor / a multi-line property in the parser (XSharp.g4 472 `END Key2=GET?`, 414 `END PROPERTY?`), while the adapter follows XsParser's block output (only END PROPERTY in BlockTokens, END+keyword as accessor block child) — the grammar allows it and the IDE view is XsParser's; no quirk because the adapter output equals XsParser — cost if wrong: lone-END properties get slightly different block tokens than a "correct" model would *Status: The "no quirk" part is superseded by F-2 (Q42).*
- **T3-2** — Ruling: a lone END that belongs to an opaque TRY/SWITCH/BEGIN LOCK inside an accessor body ending the accessor early is deferred to W4 (those statements become nodes there; corpus has no occurrence per the implementer's run) — cost if wrong: wrong accessor end for such properties until W4 *Status: Widened by T3-4.*
- **T3-3** — Ruling: the XsSyntaxGenerator change (SourceWriter.cs, FORK-NOTES.md, abstract-node override fix) is accepted outside the brief's file list — needed to build BaseParameterListSyntax, src/Compiler/src/Tools is not src/Roslyn (W1 Ruling 3 precedent) — cost if wrong: none for the compiler; generator diff to revisit
- **T3-4** — Ruling: the W4 lone-END deferral is widened to every opaque block whose closer can be a lone END inside an accessor body (BEGIN SEQUENCE, BEGIN USING/FIXED/UNSAFE/CHECKED/SCOPE, WITH, TRY, SWITCH, BEGIN LOCK; also a FOR body containing one) — reviewer showed the narrower list missed them; they become nodes in W4 — cost if wrong: Task 6 corpus run may show accessor ends cut at such END lines (then back to Task 3 as a fix round)
- **T4-1** — Ruling: the partial-class casing deviation (C660 destructor; same class as the already accepted C653 line) gets quirk number Q41 in Task 6 (XsParser files members under the first part's spelling; the adapter uses the part's own name, R18), with a cause rule if the predicates allow it — Gate A needs every remaining M line to carry an xsparser:* cause — cost if wrong: one catalogue entry to withdraw *Status: Done in Task 6 (cause `xsparser:Q41`, §5.2); its breadth is tightened in W3 (F-3).*
- **T4-2** — Ruling: P4 as implemented (second '>' only after a GT operator token; "OPERATOR + >(" is a diagnostic) stands — g4 allows Gt after any op but only the GT GT form means shift-right; only invalid code is affected — cost if wrong: one more accepted invalid form, oracle C1 would show it
- **T5-1** — Ruling: LambdaExpressionSyntax.Body is optional — XSharp.g4 codeblockCode `Expr=expression?` and the corpus has valid empty lambdas (`{ => }` MemVarSave.prg, `{o,e => }` C767.prg); a required Body would flag valid code — cost if wrong: one attribute in Syntax.xml
- **T5-2** — Ruling: comma-separated lambda bodies `{ x => a, b }` and REF/OUT/IN/PARAMS lambda parameters stay unsupported (keep today's diagnostics), no corpus occurrence — W5 if oracle C1 shows any — cost if wrong: a few V lines in W5

**Task 6 (made by the Task 6 implementer, adopted by the controller) and the controller rulings after its review**

- **T6-1** — Ruling: the `attributes` cause rules are retired — attribute lists are nodes since Task 1, so the diffs belong to the quirk rules — cost if wrong: causes only; one rule to re-add.
- **T6-2** — Ruling: Q34 is allowlisted through the new allowlistable predicate `oldCustomAttributesWithTrivia` (entry 82, 1,290 diffs, confirmed 1,290/1,290) — Gate A wants allowlisting where a predicate can express the quirk; W1 Ruling 8 precedent — cost if wrong: 1,290 A lines back to M lines.
- **T6-3** — Ruling: `member-kind` keeps only VOSTRUCT/UNION members; multi-line properties leave it with events, operators, destructors — all parsed since Tasks 3/4 — cost if wrong: a few lines relabelled.
- **T6-4** — Ruling: Q3/Q12 `when` entries for Attribute and Event only (83–88), none for Destructor — `BitmapObject.prg` is not confirmed by the formula — cost if wrong: 6 destructor lines stay M.
- **T6-5** — Ruling: Q39 and Q32 are told apart by the new side's parameter name — both give the old parameter a backwards span — cost if wrong: a misnamed cause.
- **T6-6** — Ruling: the Q19 continuation form gets a cause-only predicate (`onlyTriviaBeforeNextXmlDoc`), no `when` entry — 9 lines, keeps the allowlistable set small — cost if wrong: 9 lines stay M instead of A.
- **T6-7** — Ruling: the W2 baseline is accepted with the stress mismatch (Task 3) and the C677 residue (Task 1 scope) reported, not fixed — stop rule — cost if wrong: a fix round changes those files' entries. *Status: The stress part is superseded by T6-8: the Task 3 fix `e48c3a5316` removes the mismatch (stress re-run 0 mismatches, incremental-only, baseline unchanged). The C677 part is ruled by T6-9 (W5).*
- **T6-8** — Ruling: the stress mismatch (ArrayBase.prg:190, `GET ;ENUM` typed behind a multi-line PROPERTY: incremental reparse covers only the skipped member while a full parse attaches the GET line to the property before it) is a Task 3 defect and goes back to Task 3 as fix round 1; Task 6's stress line is re-run afterwards — plan Task 6 Step 1 expects 0 mismatches — cost if wrong: none (a real incremental/full divergence)
- **T6-9** — Ruling: VO `[ParamArray]` in a parameter list (C677.prg:29/:33, lexed as BRACKETED_STRING_CONST, which XSharp.g4:570 accepts as attributeBlock) stays unsupported in W2 and moves to W5 — Task 1's brief excluded the string form on the premise that it never stands in an attribute position, which C677 refutes only for parameters; a node shape for a string-form list is needed — cost if wrong: 14 U diffs in one file until W5
- **T6-10** — Ruling: the pre-existing gaps exposed by W2 (Win32.prg EXTERN method running over PUBLIC CONST fields; C317/TestDBF bodies running over STATIC PRIVATE fields) stay accepted cascade lines; field-modifier forms are W3/W5 — cost if wrong: cascade residue for Gate A named later

**Final review**

- **F-1** — Ruling: missing accessor END / END PROPERTY / END EVENT stay diagnostic-free in W2 (plan Task 3 interface, Review Focus 2: VO style) and are recorded as a deliberate deviation in report §10; W5 decides between a Compiler-mode diagnostic and an oracle-allowlist reason, together with the zero-accessor and mismatched-END-keyword items — corpus has no occurrence (0 new V lines) — cost if wrong: V lines appear in W3–W5 corpora containing such properties until W5
- **F-2** — Ruling: the lone-END property/accessor handling (adapter omits a lone END from BlockTokens/accessor children because XsParser.IsEndOfEntity ignores it) is catalogued as quirk Q42 (supersedes the earlier "no quirk" part of the lone-END ruling); the adapter change to stop reproducing it moves to W3 with a fixture entry — R18 — cost if wrong: one catalogue entry and a small adapter change
- **F-3** — Ruling: Q41 cause rule breadth (any case-insensitive-equal Missing/Extra pair) is tightened in W3 (separate segment compare, partial parent required) — causes only, M lines still need --accept — cost if wrong: a future adapter casing regression labelled Q41 until W3
- **F-4** — Ruling: deferred-minor triage adopted as the final reviewer proposed (resolved: T1 slot count, T2 DESTRUCTOR =>, T3 ExplicitName, T4 MemberKinds; dropped: T1 task-report diagnostics count; fix now: T1 Assert.False, T5 lambda-body truncation sample, T6 report gaps; all others deferred to W3/W4/W5 as listed in the report's hand-over list) — cost if wrong: test-guard holes (Q38 fixture entries, entry 82 width) stay open until W3

**Added by the final fix wave (not a ledger line)**

- **F-5** — Ruling: the 24 diffs in 3 files of `unexpected ':' in PropertyDeclaration` (`global::System…` expressions inside the GET bodies of `Collations.Designer.prg`, `XPPCollations.Designer.prg` and VFP.UI `Resources.Designer.prg`, §3) stay unsupported in W2 and move to W5 — they are an expression gap (`global::`-qualified names in statements) that the skipped property used to hide, not a property construct, and W2 does no expression work — cost if wrong: 24 U diffs in 3 files until W5.

## 13. Test suite

`dotnet test Artifacts\bin\XSharpSyntax.Tests\Debug\net9.0\XSharp.Syntax.Tests.dll`, pinned to the P-cores:

| State | Tests | Failed | Test time (VSTest) | Wall |
|---|---:|---:|---:|---:|
| W1 report (`a619fda452` + Task 8) | 9,096 | 0 | 2 m 1 s | 124.2 s |
| W1 final fix wave | 9,108 | 0 | | |
| Before W2 (`65bfb708a7`, scratch worktree, Debug build) | 9,108 | 0 | 2 m 11 s | |
| After Task 6 (`150f0abab7`; the time was measured at this state) | 9,260 | 0 | 2 m 15 s | 138 s |
| **After W2** (`e48c3a5316`, Task 3 fix round 1; unpinned, count only) | **9,265** | **0** | | |
| Final fix wave (working tree on `e48c3a5316`; unpinned, count only) | 9,265 | 0 | | |

The +152 tests up to `150f0abab7` are those of Tasks 1–5 (9,252 at Task 5) and the 8 net new runner tests of §5.2; `e48c3a5316`
adds the 5 cases of `IncrementalTests.Edit_BehindContinuationFlipsAccessorLine_EqualsFullParse` (§11 concern 1). The final fix
wave adds two truncation samples inside a lambda body to the `[Fact]` `RecoveryTests.Recovery_TruncatedInputs_Terminate`, so
the count does not change. The 2 m 15 s test time was not re-measured at 9,265.

## 14. Hand-over to W3–W5

Every open item of this report by wave (from §3, §4.2, §10, §11, the rulings of §12 and the final reviewer's deferred-minor
triage, Ruling F-4). Counts are final-tn.

**W3**

- Entities DEFINE, GLOBAL, VOSTRUCT, UNION, _DLL (§3; oracle first diagnostics DEFINE 133, VOSTRUCT 95, GLOBAL 81, _DLL 33
  files, §7.1); `member-kind` (VOSTRUCT/UNION members, §5.1); `C134.prg`'s attribute in front of `_DLL` (§3).
- Q42: the adapter stops reproducing the lone-END handling (END in BlockTokens / accessor block children), with a
  fixture-allowlist entry (Ruling F-2, §8.1).
- Q41 cause rule tightening: separate segment compare, partial parent required (Ruling F-3).
- Q38 fixture-allowlist entries without key: split the generic explicit-interface members into `member_signatures_q38.prg` at the
  first golden regeneration (must be done in W3).
- `member_signatures.prg`: the ellipsis parameter inside `Store<T>` and a VO `METHOD FindOwner AS OBJECT => SELF CLASS VoStore`.
- `ParserPropertyTests` / `ParserEventOperatorTests` `Truncated_RoundTrip`: assert NotEmpty diagnostics, only for samples that
  are invalid (the VO-style `PROPERTY P AS INT⏎GET` is valid by design, §10).
- An incremental test for a destructor body / a `DESTRUCTOR CLASS` member.
- Lambda tests: zero-diagnostic asserts for the `ParseExpr` cases; Array + Lambda shapes of the mixed line
  `Foo{ {a, b}, { x => x * 2 } }`.
- Allowlist entry 82 narrowing (new `^\[[\s\S]*\]$`, old starting with a comment, `#` or white space), with
  `when-entries-harness.py` kept as a standing check (§5.3).
- Q19 `NewEndInTriviaGap` bounded by the doc-block start instead of `next.Span.Start` (§5.2).
- Field-modifier forms behind the accepted `cascade` lines of `Win32.prg`, `C317.prg`, `TestDBF.prg` (§11 concern 3; Ruling
  T6-10: W3/W5).

**W4**

- Block lambdas `{ =>` at the end of a line with statements (§3: LocalDeclarationStatement 56 / 2, ReturnStatement 12 / 2,
  ExpressionStatement 1).
- LOCAL FUNCTION/PROCEDURE inside methods: `entity: END FUNCTION` 43 / 5, `END PROCEDURE` 3 / 1 (§3); 1,155 of the 1,331
  `cascade` lines are in the four test files that contain them (§4.2).
- FoxPro `PUBLIC`/`PRIVATE` memvar statements that XsParser takes as fields (`cascade`, §4.2); oracle options and `HasMemVars`
  for the 15 "ANTLR error, new ok" files (§7.2).
- Statement constructs now visible inside members (`THROW`, `SWITCH`, `TRY`, `VAR` in IF, … §6.3; oracle XS1073 `VAR` 116,
  `'TO' expected` 15, part of `'identifier' expected` 306 and unexpected `{` 16, §7.1).
- A lone END of an opaque block inside an accessor body (BEGIN SEQUENCE, BEGIN USING/FIXED/UNSAFE/CHECKED/SCOPE, WITH, TRY,
  SWITCH, BEGIN LOCK; a FOR body containing one) ends the accessor early (Rulings T3-2, T3-4; no corpus occurrence, §10).
- Clean-ups: the BlockBuilder accessor END emission duplicates `Close`'s two-child END emission; `IsEndOfStatementKind`
  duplicates `IsEndOfStatement` (`XsLanguageParser.cs:89`).

**W5**

- Diagnostics: missing accessor END / END PROPERTY / END EVENT, the zero-accessor property and the mismatched accessor END
  keyword — a Compiler-mode diagnostic or an oracle-allowlist reason (Ruling F-1, §10); a better message than "PLUS expected" for
  a missing operator token (§10).
- C677 VO `[ParamArray]` string-form attribute lists in parameter lists, 14 U diffs (Ruling T6-9, §11 concern 2).
- `unexpected ':' in PropertyDeclaration` 24 / 3, `global::` in GET bodies (Ruling F-5).
- The `… in ClassDeclaration` single-token rows: 14 rows, 36 diffs, 7 files (§3).
- `unexpected '?' in PropertyDeclaration` 85 / 16 (null-conditional `?:`), `unexpected ':' in MethodDeclaration` 10 / 2,
  `'METHOD' in AccessDeclaration` 5 / 2, the C461 rows (including `'INT' in MethodDeclaration` 2) (§3); oracle `')' expected` 48
  and unexpected `?` 11 (§7.1).
- Lambdas: comma-separated bodies, REF/OUT/IN/PARAMS parameters (Ruling T5-2), mixed typed/untyped parameters.
- `C431.prg` `GETSET` UDC property (§6.2, `unattributed`).
- Q16 `IsExpressionCutAtComparison`: require the cut inside an unclosed bracket (§5.2).
- `ParseAttributeLists` overshoot fallback: drop the `Reset(groupStart)` or assert it is unreachable.

**W3–W5, not assigned to one wave** (Gate A residue, §4.2): `unattributed` 235 (W1/R2 residue and `C431`), `if-contains` 138 and
`if-region` 8 (Q20/Q21 shapes of W0); `cascade` beyond the W4 files above.

**Perf step** (only if the net48 incremental p95 approaches the 10 ms limit): `IsAtAccessorBodyEnd` runs up to three bracket-group
scans per statement.

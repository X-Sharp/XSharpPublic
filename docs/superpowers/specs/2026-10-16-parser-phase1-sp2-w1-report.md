# Phase 1 SP2 W1 Report: Types and Type Declarations

| | |
|---|---|
| **Status** | Wave report of W1 (spec §5 row W1, §4.4), plan Task 8 |
| **Date** | 2026-10-16 |
| **Spec** | `2026-10-14-parser-phase1-sp2-grammar-gaps-design.md` (§2 gates, §4.2 adapter and quirk catalogue, §4.4 wave procedure) |
| **Plan** | `docs/superpowers/plans/2026-10-16-parser-phase1-sp2-w1.md` (commit `9a22065a0d`, base `e8e26de154`) |
| **Basis** | W0 report `2026-10-15-parser-phase1-sp2-w0-report.md` (cited as W0); report 2 `2026-10-13-parser-phase1-diff-report-2.md` (R2) |
| **Branch** | `feature/parser-phase1-diff`, measured commit `a619fda452` (Task 7) plus the working-tree changes of Task 8 (runner attribution, allowlist, baseline, fixtures; §5, §8). The new parser and the adapter are those of `a619fda452` |
| **Corpus** | Core/VO, 2,358 files (unchanged since R1) |
| **Old side** | `Artifacts\Shared\Debug\XSharp.VSParser.dll` (2026-10-14 19:00:47) and `XSharp.CodeModel.dll` (19:00:50), as in W0; not rebuilt. `dump-info.json` of every run shows these two paths |
| **Evidence** | `phase1-evidence/sp2-w1/`: `report.json.gz` and `report.md` of the final run (final-tn), `self-check.md`, `bench-before.json` / `bench-after.json` (§9), `accepted-files.tsv` (every accepted file with its entries and reasons, §6), `when-entries-harness.py` and its output `when-entries-confirmed.txt` (§5.3), `oracle-first-diagnostic.txt` (§7) |

## 1. Result

**Every type reference and every type-level declaration of the W1 construct list is a real node now; the corpus run with the oracle exits 0 against the updated baseline, with zero crashes. Mismatches drop from 10,831 to 3,081; the `enum` cause is gone and `cascade` falls from 8,906 to 1,089.**

| Run | Unsupported | Allowlisted | Mismatch | A lines | V lines | Crash | Exit |
|---|---:|---:|---:|---:|---:|---:|---:|
| Before W1 (W0 final, `e8e26de154` baseline) | 78,940 | 48,519 | 10,831 | 3,086 | 1,460 | 0 | 0 |
| **After W1** (final-tn, new baseline) | **70,458** | **56,259** | **3,081** | **4,626** | **1,206** | **0** | **0** |
| Change | −8,482 | +7,740 | −7,750 | +1,540 | −254 | 0 | |

- **Construct list** (§3): 13 of the 18 rows are closed (0 diffs). Open: the `'<'` row keeps 329 of 1,367 diffs (generic *member* declarations `METHOD M<T>` / `FUNCTION F<T>`, moved to W2 by Ruling 10, §11); `'.'` in Method/Local/Function (242, classified in §10.1, W2/W4), `'?'` (28 of 29, null-conditional `?:` expressions, W5) and `'OF'` (4 of 39, an `ARRAY OF INT {5} {…}` creation expression, W5) are left only where they are not type positions; `END CLASS` keeps 15 of 40 (classes the new side ends early at a member-level gap such as a `LOCAL FUNCTION`, W4).
- **Accepted** (§6): 471 new `M` entries, 1,540 new and 2 changed `A` entries, 134 unsupported+ counts and 1 new `V` line, in 273 files, each file accepted alone with `--accept <file>` after review. None of them is a W1 new-parser error; two exposed pre-existing new-parser gaps outside W1 moved to W2 (§11: generic member declarations, Ruling 10; constructor `AS VOID`, Ruling 11).
- **Runner** (§5, Ruling 8): `CauseAttributor` runs the quirk rules before `enum`, has causes for Q5, Q19 with a trailing comment, Q22–Q24, Q26–Q28, inline attributes and a successor cascade; three new allowlistable predicates with 13 `when` entries (69–81) freeze 533 diffs, all 533 confirmed by an independent formula.
- **New quirks** (§8.1): Q22–Q32 (Q22–Q29 named in Tasks 2–5, Q30–Q32 here).
- **Oracle** (§7): 1,191 "ANTLR ok, new error" (W0 1,446) and 15 "ANTLR error, new ok" (W0 14); 255 W0 `V` lines are fixed, one is new (R868, the memvar class of W0 §5.2). `USING`, `BEGIN NAMESPACE`, `ENUM`, `INTERFACE`, `STRUCTURE` and `DELEGATE` no longer occur as first diagnostics.
- **Cost** (§9): Gate 0 passes. net48 incremental p95 with diagnostics 4.36 ms (limit 10; before W1 4.98), full parse net48 3,165 ms vs lex + XsParser 10,293 ms. The VO 10k document alone (reported only): net9 p95 with diagnostics 13.48 ms (before 14.31). Test suite 9,096 tests in 2 m 1 s (before 8,938 in 1 m 59 s).

## 2. Runs

Commands from the repository root, output in the session scratchpad, corpus runs pinned to the P-cores (`cmd /c "start "" /affinity FFFF /b /wait <exe> <args>"`; the exit code is the one in `report.md`, `start /wait` does not pass it on). Build: `msbuild src\XSharpSyntax.slnx -restore -p:Configuration=Debug -p:Platform=AnyCPU` (exit 0, no change in `XSharpCodeAnalysis\Generated`), rebuilt once after the runner changes of §5.

| Run | Command | Unsupported | Allowlisted | Mismatch | Baseline result | Exit | Wall |
|---|---|---:|---:|---:|---|---:|---:|
| self | `--self-check` | 0 | 0 | 0 | 0 differences | 0 | 183.0 s |
| w1 | (default, oracle on), runner of `a619fda452` | 70,458 | 55,726 | 3,614 | M new 992, changed 0, fixed 8,209; A new 1,007, changed 2; unsupported +134/−2,130; V new 1, fixed 255 | 1 | 483.8 s |
| w1b | same, after the runner changes of §5 | 70,458 | 56,259 | 3,081 | M new 471, fixed 8,221; A new 1,540, changed 2; unsupported +134/−2,130; V new 1, fixed 255 | 1 | 554.8 s |
| w1-update | `--update-baseline` | 70,458 | 56,259 | 3,081 | fixed entries, lowered counts and fixed V lines taken over | 1 | 447.4 s |
| acc-1…273 | `--files <f> --update-baseline --accept <f>`, one run per reviewed file (§6), unpinned | | | | each: new 0, changed 0, unsupported +0 after the update | 0 (all 273) | 0.6–11.3 s |
| **final-tn (evidence)** | (default, 16 threads) | 70,458 | 56,259 | 3,081 | all 0; A and V new/changed/fixed 0 | **0** | 700.8 s |
| final-t1 | `--threads 1` | 70,458 | 56,259 | 3,081 | all 0 | 0 | 910.9 s |

**Thread check** (plan Step 3): `jq -c '.diffs, .oracle' report.json` of final-tn and final-t1 are identical (MD5 `12b9d227748d14e2a4ceb67a498e3c99` for both), and `diff -rq` of the two `new\` folders is empty. Both runs: crashes old 0, new 0, comparer 0, oracle 0.

`baseline.tsv` after W1: 14,010 lines (header, 2,358 `F`, 3,081 `M` (W0 10,831), 4,626 `A` (3,086), 2,738 `U` (4,644; counts sum to 70,458), 1,206 `V` (1,460)), UTF-8 without BOM, LF. `git diff --numstat`: 2,323 added, 10,693 removed.

## 3. Construct list

The plan's list (post-W0 run, `e8e26de154`), diffs / files before and after (final-tn `unsupportedConstructs`):

| Construct | Task | Before | After | Result |
|---|---|---:|---:|---|
| entity: ENUM | 6 | 2,939 / 68 | 0 | closed |
| entity: USING (incl. `USING x := y`, `#using`) | 3 | 2,917 / 727 | 0 | closed; the statement forms `USING VAR`/`USING IMPLIED` now show as `USING` 28 / 9 (W4, they were inside the skipped entity before) |
| entity: BEGIN NAMESPACE | 3 | 431 / 424 | 0 | closed |
| unexpected '<' in Method/Local/Field/Function/Constructor/Class/Access Declaration | 2 | 1,367 | 329 | type positions closed (Local 343, Field 303, Constructor 28, Class 22, Access 9 → 0). Left: `unexpected '<' in MethodDeclaration` 138 / 15 and `in FunctionDeclaration` 191 / 4, all generic member declarations (`METHOD GetValue<T>(…)`, `FUNCTION AEval<T>(…)`, with WHERE clauses); moved to W2 (Ruling 10) |
| unexpected 'IMPLEMENTS' in ClassDeclaration | 4 | 278 / 108 | 0 | closed |
| unexpected '.' in ClassDeclaration | 4 | 196 / 91 | 0 | closed |
| unexpected '.' in Method/Local/Function Declaration | 2 (classify) | 242 / 20 | 242 / 20 | not type positions (§10.1) |
| entity: DELEGATE | 6 | 123 / 31 | 0 | closed |
| entity: INTERFACE | 4 | 91 / 48 | 0 | closed |
| entity: STRUCTURE | 4 | 88 / 47 | 0 | closed |
| unexpected '>' in Local/Field Declaration | 2 | 45 / 8 | 0 | closed |
| entity: END CLASS (end of a nested type) | 5 | 40 / 8 | 15 / 3 | nested types closed; the 15 are classes the new side ends early at a member-level gap, e.g. `LOCAL FUNCTION _Throw` inside a method (`XSharp.RT.Tests/DbfTests.prg:598`, W4), so their `END CLASS` stands alone |
| entity: END NAMESPACE | 3 | 36 / 13 | 0 | closed |
| unexpected 'OF' in Local/Method/Function Declaration | 2 | 39 / 9 | 4 / 1 | types closed; left `VAR aArray := ARRAY OF INT {5} { … }` (`C797.prg:3`), a typed array-creation expression (W5) |
| unexpected '?' in Property/Local/Method Declaration | 2 | 29 / 8 | 28 / 8 | nullable types closed (1); the rest is the null-conditional `?:` operator in expressions (`frameMethod?:DeclaringType`), W5 |
| unexpected '(' in ClassDeclaration (primary constructor) | 4 | 10 / 6 | 0 | closed |
| entity: END STRUCTURE / END INTERFACE / END RECORD / RECORD | 4 | 17 / 6 | 0 | closed |
| entity: NAMESPACE (file-wide) | 3 | 1 / 1 | 0 | closed |

Unsupported in total: 78,940 → 70,458 (−8,482). The rows above go from 8,889 to 618 diffs (−8,271); the other constructs change by −211 net: constructs that were hidden inside a skipped entity are now visible inside the parsed type (`attributes in StructureDeclaration` 181, `in DelegateDeclaration` 75, `in EnumDeclaration` 45, `in InterfaceDeclaration` 4, all W2; the `USING` statement 28; the raised counts of §6.3), while others went down with their skipped parents.

## 4. Mismatches by cause

### 4.1 Before and after

| Cause | Before W1 | After W1 | Fixed | New | Known re-attributed |
|---|---:|---:|---:|---:|---:|
| cascade | 8,906 | 1,089 | 7,879 | 23 | +39 |
| attributes | 1,096 | 1,208 | 147 | 250 | +9 |
| unattributed | 453 | 333 | 84 | 23 | −59 |
| enum | 111 | **0** | 111 | 0 | |
| if-contains | 111 | 135 | | 27 | −3 |
| if-region | 10 | 12 | | 2 | |
| member-kind | 54 | 64 | | 4 | +6 |
| xsparser:Q3/Q12 | 90 | 147 | | 57 | |
| xsparser:Q22 | – | 28 | | 28 | |
| xsparser:Q23 | – | 12 | | 12 | |
| xsparser:Q24 | – | 18 | | 18 | |
| xsparser:Q26 | – | 24 | | 16 | +8 |
| xsparser:Q27 | – | 8 | | 8 | |
| xsparser:Q28 | – | 3 | | 3 | |
| **Total** | **10,831** | **3,081** | **8,221** | **471** | 0 |

The causes of the fixed entries come from W0's `report.json` (`sp2-w0/report.json.gz`), joined on the identity (path, area, rule, key, field, by occurrence). "Known re-attributed" is the net change of cause of entries that are in both baselines (a cause depends on the other diffs of the file, which W1 changed, and on the rule changes of §5). Transitions: unattributed → cascade 48 (mostly the successor rule), unattributed → attributes 9 (inline attributes), unattributed → Q26 8, cascade → member-kind 6, cascade → unattributed 6, if-contains → cascade 3. 533 of the "fixed" entries are not gone but moved to frozen `A` lines by the new `when` entries 69–81 (§5.3); the rest are gone because the new parser now matches XsParser.

### 4.2 What is left (the push-gate view)

Gate A (spec §2.1) wants only `xsparser:*` causes. After W1, 240 of 3,081 `M` lines carry one (W0: 90); the others are, in order of size:

- **cascade 1,089**: Missing/Extra entities and their locals under constructs of later waves (attributes, multi-line PROPERTY, explicit interface members `METHOD IFoo.Bar`, VOSTRUCT/UNION members), and 23 new ones (C461 Q29 nesting 4, explicit interface members 7, entity ends running over an unsupported successor 12, §5.2).
- **attributes 1,208**: W2. 170 of the 250 new are `customAttributes` of fields with an attribute on their own line (`[FieldOffset(0)] PUBLIC b1 AS BYTE`, ACEStructures.prg 92, Usual.prg 22, Conversions.prg 19).
- **unattributed 333**: 310 known (R2 residue: memberless-class ends, `SET DEFAULT TO` blocks, local-level shapes) and 23 new (§6.2).
- **if-contains 135, if-region 12**: Q20/Q21 shapes of W0 (`Workareas.prg` before `#ifdef AUTOCLOSETIMER`, `DataObject.prg` `NoMethod` doc comment before `#ifdef DOC`).
- **member-kind 64**: multi-line properties, events, operators (W2).

## 5. Runner changes (Ruling 8)

### 5.1 New predicates (`OldFacts.cs`)

Allowlistable (XsParser quirks, usable in `when`):

| Predicate | Quirk | Definition |
|---|---|---|
| `oldEndsBeforeNextType` | Q5 | the old entity is a type of XsParser's types loop (Class, Structure, Interface, Delegate, Enum, VOStruct, Union, Namespace) and, for the first later entity of such a kind, old `span.stop` = its start − 1, `endColumn` = 0, `endLine` = its start line − 1 (XsParser.prg:372-380) |
| `oldNamespaceWithoutEnd` | Q26 | the old entity is a Namespace whose block tokens have BEGIN and no END |
| `lineEndBeforeNextXmlDoc` | Q19 | a `span.stop`/`span.endColumn` diff; the next old entity has XML doc; only blanks and comments (`//…`, `/*…*/` closed on the line) follow the old stop on its line; New − Old is the distance from the old stop to the last character of the line break. Covers the delta −2 form of entries 30/31 and the trailing-comment form (`MEMBER Exact := 1 // LOGIC`, delta −13) |

Cause only (not allowlistable): `oldHasCustomAttributes` (the old entity has `customAttributes`: an attribute on the member's own line, which XsParser keeps out of SourceCode, so `oldStartsWithAttribute` misses it) and `oldNamespacePopped` (an Entities Value diff; the old file has a namespace without END, and the diff is on a Namespace's `span.*`/`blockTokens*`, on the field `namespace`, or on a span end whose old end line is an `END NAMESPACE` line; restricted to Value diffs in fix round 1, which changed no cause in the corpus).

### 5.2 Rule order and new causes (`CauseAttributor.cs`)

`cascade` → `if-region` → `attributes` (SourceCode starts with `[`, attributed twin) → **`xsparser:Q26`** → Q3/Q12 → Q14a → Q4 → Q13 → unnamed-local → Set( → Q17 → Q19 (delta −2 with own XML doc, **or `lineEndBeforeNextXmlDoc`**) → **`xsparser:Q5`** → **type-text quirks Q22, Q23, Q24, Q27, Q28** → **`enum`** (moved here) → **`attributes` (`oldHasCustomAttributes`, Entities)** → **`cascade` (span end of an entity whose next old entity is an Entities MissingInNew diff)** → `if-contains` → `member-kind` → `unattributed`.

The type-text rules look at the shape of a Value diff whose new value extends the old one (rest = New without the Old prefix): Q22 Old has `<` and the rest starts with `>`; Q23 Old ends with `>` and the rest starts with `[`; Q24 Old ends with `GLOBAL` and the rest starts with `::`; Q27 an Interface's `interfaces` with an empty Old, or its `sourceCode` whose rest starts with `,`; Q28 `constraints` ending in `NEW()` whose rest starts with `,`, or `sourceCode` whose rest starts with `NEW(`. Fields: `typeName`, `parameters[i].typeName`, `sourceCode` (Q27/Q28 as named). A second pass gives an unattributed `parameters[i].*` diff the Q22/Q23/Q24 cause of `parameters[i].typeName` of the same key, and a Locals Value diff that of the local's `typeName` (the span, name and `isArray` follow from the shortened type text).

Tests (red not recorded separately: written with the code, all green on the first run): `OldFactsTests` 9 new facts (`Fact_OldEndsBeforeNextType_True/False`, `Fact_OldNamespaceWithoutEnd`, `Fact_OldNamespacePopped_True/False`, `Fact_LineEndBeforeNextXmlDoc_True/False`, `Fact_OldHasCustomAttributes`) plus the name/allowlistable tables; `CauseAttributorTests` 6 new (`Attribute_EnumMemberQuirks_BeforeEnumRule`, `Attribute_OneLineTypeEndBeforeNextType_IsQ5`, `Attribute_NamespacePopped_IsQ26`, `Attribute_TypeTextQuirks`, `Attribute_InlineCustomAttributes_IsAttributes`, `Attribute_EndRunsOverMissingSuccessor_IsCascade`). Fix round 1 added `Attribute_NamespaceMissingInPoppedFile_IsNotQ26` and two negative asserts in `Fact_OldNamespacePopped_False`. The existing `enum` tests (MissingInNew members) are unchanged and green. README updated (predicates and causes).

### 5.3 New allowlist entries: matches X, confirmed Y

Entries 69–81 are appended (the indexes of 0–68 do not change). Confirmation formulas, implemented in `phase1-evidence/sp2-w1/when-entries-harness.py` (`python -I when-entries-harness.py <run-dir> <repo-root>`, over a run's `report.json`, old dumps and the source; it does not use the runner's predicates; output `when-entries-confirmed.txt`):

- Q26: (a) a FUNCTION/PROCEDURE/DEFINE/GLOBAL/_DLL line lies between the namespace's BEGIN line and the next `END NAMESPACE` line, or (b) the line after the old namespace end is an `END METHOD`/`END FUNCTION`/… line (XsParser.prg:329-345 unwinds the entity stack at an END line whose member is no longer on it; `XSharp.VFP.Tests/CopyToTests.prg`, `CursorToXmlTests.prg`, where FoxPro `PUBLIC aValues` statements had become fields).
- Q5: the old SourceCode is one line (or the entity is a namespace), and the first source line after the old end line that is not blank, a `///` line or an attribute line starts a type (`CLASS`, `STRUCTURE`, `INTERFACE`, `DELEGATE`, `ENUM`, `VOSTRUCT`, `UNION`, `RECORD`, `BEGIN NAMESPACE`, after modifiers).
- Q19 (mechanism check, fix round 1): XsParser ends the previous entity at `tokenBefore`, which stays at the last token before the next entity's `///` block (XsParser.prg:173, 220-224). So: the next old entity has XML doc; walking up from its start line over its `///` lines gives the doc block; the last code character (comments removed) on the lines above that block must be exactly the old `span.stop`; and New − Old must be the distance from there to the last character of that line's line break.
- Q3/Q12 (enum members): old `span.stop` ≥ the offset of the last non-blank character of the file (R2 §6.2).

| Entries | Quirk | Area, kind, field | `when` | X | Y |
|---|---|---|---|---:|---:|
| 69, 70 | Q26 | Entities Namespace `blockTokens[2]`, `[3]` | `oldNamespaceWithoutEnd` | 15 / 15 | all |
| 71, 72, 73 | Q26 | Entities Namespace `span.stop` / `endLine` / `endColumn` | `oldNamespaceWithoutEnd` | 15 each | all |
| 74, 75, 76 | Q5 | Entities `span.stop` / `endLine` / `endColumn` (any kind) | `oldEndsBeforeNextType` | 37 / 33 / 93 (Delegate 33/30/89, Namespace 2/2/2, Interface 1/1/1, Class 1/0/1) | all |
| 77, 78 | Q19 | Entities `span.stop` / `endColumn` (any kind) | `lineEndBeforeNextXmlDoc` | 122 / 122 (EnumMember 105, Field 12, Property 4, Assign 1) | all |
| 79, 80, 81 | Q3/Q12 | Entities EnumMember `span.stop` / `endLine` / `endColumn` | `oldIsLastEntity` | 17 each | all |
| **69–81** | | | | **533** | **533** |

## 6. Accepted entries

Every new, changed and unsupported+ entry of w1b was reviewed against the source (classes below, with examples); each of the 273 files was then accepted alone. The per-file list with its entries is `phase1-evidence/sp2-w1/accepted-files.tsv`.

### 6.1 Frozen `A` lines (1,540 new, 2 changed; 214 files)

| Class | Entries | Files | Reason |
|---|---:|---:|---|
| Q4 (58–60) | 866 | 144 | Members of types that were Unsupported before W1 (INTERFACE, STRUCTURE, ENUM, generic and dotted classes, classes in BEGIN NAMESPACE) now have matching keys; the last member before the next entity has XsParser's Q4 end. Every new `span.endLine` is lower than the old one (old past the END line) |
| Q19 (77, 78) | 244 | 12 | §5.3. `State/EnumSet.prg` 204 (members `MEMBER Exact := 1 // LOGIC` followed by `/// <include …/>`), `RddEnums.prg`, `Memo.prg` `END_MEMO`, `FixedMemory.prg` fields, `WinBool.prg`, `WinDate.prg`, `IRDD.prg` `RecId`, `R922.prg` (the R2 b-nx Q19 element) |
| Q5 (74–76) | 163 | 28 | §5.3. Single-line DELEGATEs (`ACE.prg` 71), `C461` ITest1, `C667` Developer, popped namespaces |
| Q3/Q12 (43–57, 79–81) | 147 | 49 | Last entity of the file now matched: enum members (17 elements), properties/fields/constructors of now-parsed types |
| Q26 (69–73) | 75 | 15 | §5.3 |
| Q17 (67, 68) | 42 | 1 | Locals of members of a now-parsed class with a long attribute/class prefix (formula entries) |
| Q14a (33–42) | 3 | 1 | Member before a pseudo-entity |
| **changed** Q4 | 2 | 1 | `C344.prg` `Foo|Constructor|.ctor|0` `span.stop` 424 → 433 and `endColumn` 30 → 39: the parameter `Action<OBJECT>` is now read to its `>` (Task 2), so the new end moved; old (Q4) unchanged |

### 6.2 New `M` lines (471; 79 files)

| Class | Entries | Reason |
|---|---:|---|
| attributes | 250 | 170 `customAttributes` of inline-attributed fields of now-parsed structures/classes, 22 `xmlComments`/`startOfXmlComments` of such fields (the new side loses the doc comment before an attributed line), 58 attributed methods/properties (`[DllImport…]`, `[MethodImpl…]`, `[Fact]`). W2 |
| xsparser:Q3/Q12 | 57 | Last members at the end of the file, mostly interface members (`IOrder.prg` `Flush`, `C564`, `IDbNotify`, `IMacroCompiler`: XsParser takes body-less interface members as single-line and extends the last one to EOF) and 3 last delegates. Method/Assign kinds stay `M` (R2 §6.3: `oldIsLastEntity` cannot separate them) |
| xsparser:Q22 | 28 | `Dictionary<K, LinkedListNode<LRUCacheItem<K, V>>>` typeName/sourceCode end at the first `>` of `>>` (BufferedFileStream, CdxPageList, NtxPageList, OOP, Globals, Collection, PropertyContainer, ListView, Window) |
| if-contains | 27 | Q20 shape of W0 (`Workareas.prg` fields/ctor before `#ifdef AUTOCLOSETIMER`, `Keyboard.prg`/`OleAutoObject.prg` USING before an excluded region, `CdxHelpers.prg`, `MemVar.prg`, `Abstract.prg`/`DataObject.prg`) |
| cascade | 23 | 12 ends running over an unsupported successor (`SQLHelpers.prg` method before `INTERNAL CONST` fields, `CdxHelpers.prg`/`TableInfo.prg` static constructors before `INTERNAL STATIC` fields, `TestDbfNtx.prg` before `STATIC PRIVATE` fields); 7 locals of explicit interface members (`IEnumerable.GetEnumerator`, W2); 4 C461 Q29 nesting |
| xsparser:Q24 | 18 | `AS GLOBAL::System…` (`C317`, `Resources.Designer.prg`, `Collations.Designer.prg`, `XPPCollations.Designer.prg`) |
| xsparser:Q26 | 16 | `C063` (nested namespace: the inner END NAMESPACE closes the outer one, 6, and the function before it ends on that line, 3), `VoTests.prg` function ending on END NAMESPACE 3, `R900`/`GetWord.prg` types after the popped namespace without `namespace` in XsParser 4 (8 more such lines were already in the baseline as `unattributed`) |
| xsparser:Q23 | 12 | `C715` locals `List<INT>[]`, `SortedList<INT,STRING>[][]`, `[,]` (typeName, isArray, span) |
| xsparser:Q27 | 8 | `INTERFACE IVOPanel INHERIT IVOControl, IVOControlContainer` (`Interfaces.prg`, `_Interfaces.prg`) |
| member-kind | 4 | `State.prg` `EpochYear` multi-line property, `OOPTests.prg` `PrivateSET` (W2) |
| xsparser:Q28 | 3 | `C892` `WHERE K IS NEW() WHERE T IS STRUCT` |
| unattributed | 23 | `C556` fixed-size buffer fields 2 (**Q31**: the `buf` ExtraInNew partners of XsParser's `FIXED` fields), `DbRecord.prg` parameter `record AS DbRecord` 5 (**Q32**), local-level shapes 13 (`ADSIndex.prg` `res`, `PropertyContainer.prg` `desc` ×3, `AXSqlRDD.prg` `strValue|1` ×4, `Conversions.prg` `nRet` ×2 and `Xml.prg` `oDecimal` ×3 are Q16; W4), `Array.prg` expression-bodied method sourceCode (`=> …`, same class as R780/R781/C911, W2), `OOPTests.prg` `ENDPROC` block token (same class as C922/R935), `TestDBF.prg` constructor `AS VOID` (§11 concern 2) |
| if-region | 2 | `DataObject.prg` `NoMethod`: Q21 (W0) |

### 6.3 Unsupported+ (134 counts in 89 files) and V (1)

- `attributes in …Declaration` 1,119 diffs in 63 files: attribute lines inside types that were skipped as a whole before (W2).
- Statement and member gaps that were inside skipped entities before: `USING` (statement form) 28 / 9, `PRIVATE`/`PROTECTED`/`INIT` in PropertyDeclaration 15, `'<' in MethodDeclaration` 10 (generic methods, W2 by Ruling 10), `CATCH` 5, `YIELD` 5, `BEGIN LOCK` 4, `=>` 18, `'{' in LocalDeclarationStatement` 8, `entity: GLOBAL` 8, IfStatement tokens (`VAR`, `IDCASE`, `RESULT`, `UVALUE`, `_`) 10, other single tokens 14.
- `V` new: `R868.prg` ANTLR error / new ok: `PUBLIC &cName := 42` / `PRIVATE MyPrivate` memvar statements, the class of W0 §5.2 (oracle options, W4). Before W1 the file had a `USING` error as well.

No new `V` line is a new-parser grammar error, so the oracle allowlist stays empty.

## 7. Oracle start set

final-tn, 2,358 files:

| ANTLR | New parser | Files (W0) |
|---|---|---:|
| ok | ok | 1,035 (780) |
| ok | error | 1,191 (1,446) |
| error | ok | 15 (14) |
| error | error | 117 (118) |

Disagreements 1,206 = `V` lines; allowlisted 0. First-error ordinals of the 117 error/error files: equal 50, different 67.

### 7.1 By the new parser's first diagnostic (1,191 "ANTLR ok, new error")

From `report.json` `newFirstDiagnostic` (Task 1), grouped by entity keyword (XS9002), token (XS1073) or message (XS1003); full list in `oracle-first-diagnostic.txt`:

| First diagnostic | Files | Wave |
|---|---:|---|
| XS1073 unexpected `[` (attribute) | 298 | W2 |
| XS1003 `'identifier' expected` | 190 | W4/W5 (statements and expressions; at `CATCH … AS`, `ENDIF`, `PRIVATE x := <STRING>{…}` and the like, previously hidden behind an earlier USING/NAMESPACE diagnostic) |
| XS9002 entity `DEFINE` | 126 | W3 |
| XS9002 entity `PROPERTY` (multi-line or indexed) | 104 | W2 |
| XS9002 entity `VOSTRUCT` (+ `UNION` 1) | 93 | W3 |
| XS9002 entity `GLOBAL` (+ `STATIC GLOBAL` 1) | 81 | W3 |
| XS1073 unexpected `VAR` | 61 | W4 |
| XS9002 `[assembly: …]` / attribute line | 39 | W2 |
| XS9002 entity `_DLL` | 30 | W3 |
| XS1003 `')' expected` | 28 | W5 |
| XS9002 entity `DESTRUCTOR` / `EVENT` / `OPERATOR` | 20 / 10 / 5 | W2 |
| XS1073 unexpected `PRIVATE` | 14 | W2/W4 |
| XS1003 `'TO' expected` | 10 | W4 |
| XS1073 unexpected `{` / XS1003 `'}' expected` / unexpected `:` / `=` | 7 / 7 / 7 / 6 | W4/W5 |
| XS1073 unexpected `<` (generic method declaration, e.g. `C131.prg` `METHOD GenericMethod<T>()`) | 6 | W2 (Ruling 10) |
| the rest, 1–5 files each (`_INIT` 5, `AS` 4, `?` 4, `,` 4, `INIT` 4, `MEMVAR` 2, `OF` 1, …) | 49 | W2–W5 |
| **Total** | **1,191** | |

By message: XS9002 513, XS1073 442, XS1003 236. W0's W1 rows are gone: `USING` (690 files), `BEGIN NAMESPACE` (67), `ENUM`/`INTERFACE` (21/21), `STRUCTURE`/`DELEGATE` (12/10), generic `<…>`/`OF` (14 → 6 generic method declarations + 1 `ARRAY OF` expression).

### 7.2 "ANTLR error, new ok" (15)

W0's 14 memvar files plus `R868.prg` (§6.3). Unchanged decision: oracle options and `HasMemVars` in W4.

## 8. Quirks, node shapes, goldens and fixtures

### 8.1 New quirks (catalogue R1 appendix B, R2 §8, W0 §4.1)

| Quirk | Description | Source | Evidence | Decision |
|---|---|---|---|---|
| **Q22** | A generic argument list closes at the first `>`: in `Dictionary<STRING, List<INT>>` the second `>` is left over (type text, span, sourceCode end early; in a parameter list the rest of the header is lost) | XsParser ParseTypeName/ParseTypeSuffix | 28 `M` (§6.2), fixtures `types.prg` | cause `xsparser:Q22`, no predicate (needs Old/New prefix) |
| **Q23** | One type suffix only, and the generic argument list counts as it: a rank after `List<INT>` is dropped | same | `C715` 12 | cause `xsparser:Q23` |
| **Q24** | `GLOBAL::System.String` is the type `GLOBAL` | same | 18 | cause `xsparser:Q24` |
| **Q25** | `USING STATIC UNSAFE x` gets Static only (isUnsafe never set) | ParseUsing | fixture `namespaces.prg` | fixture entry |
| **Q26** (decided here) | A BEGIN NAMESPACE leaves XsParser's entity stack before its END NAMESPACE: a FUNCTION/PROCEDURE pops it (a namespace has no members, `mustPop`, XsParser.prg:274-322), or an END line whose member is not on the stack unwinds it (XsParser.prg:329-345). END NAMESPACE then closes nothing (or the outer namespace, `C063`); the namespace has no END tokens and the types loop gives it the Q5 end or, as the last type, the end of the file; types after it get no namespace | as named | 15 namespaces in 15 files: 75 `A` (entries 69–73: blockTokens[2]/[3] 15/15, spans 45; all confirmed by the formula), plus 24 `M` with cause `xsparser:Q26`: `C063` 9 (ns.One's END tokens and end moved to the inner END NAMESPACE, 6; the function before it, 3), `VoTests.prg` 3 (function end on END NAMESPACE), 12 `namespace` fields of types after a popped namespace (`GetWord.prg` 7, `R900` 2, `Program.prg` 2, `C564` 1). Task 3's split (blockTokens[2] 30, [3] 4, span 53) was a smoke run on the Task 3 code, before Tasks 4–7 changed the other entities of those files | `when` entries 69–73; fixture `namespaces.prg` (`Fixture.Popped`) |
| **Q27** | Only the first INTERFACE parent is read | ParseTypeDef | 8 | cause `xsparser:Q27` |
| **Q28** | `NEW()` is returned without being consumed, later WHERE clauses are lost | ParseTypeParameterConstraint | `C892` 3 | cause `xsparser:Q28` |
| **Q29** | Every type after a type without END line (VO class, broken interface END) is nested under it | XsParser.prg 274-322 | `C461` 4 cascade lines + 3 Q5 | fixture `vo_classes_q29.prg`; corpus lines stay `cascade` |
| **Q30** (new) | `IsEndOfEntity` knows only `END ENUM`; the grammar's bare `END` (XSharp.g4:318 `END ENUM?`) does not close an enum | XsParser.prg:1203-1222 | no corpus occurrence | catalogue only. The new parser also accepts `END xyz` and ignores a member line without a name: deliberate deviations in invalid code (Task 6) |
| **Q31** (new) | `ParseVisibilityAndModifiers` has no FIXED case, so in `EXPORT UNSAFE FIXED DIM buf[100] AS BYTE` the modifier loop stops at FIXED and XsParser makes a Field named `FIXED` (the rest of the line is lost); the new side has the field `buf` | XsParser.prg:712-785 | `C556`: the W0 baseline already had `myStruct|Field|FIXED|0` and `myClass|Field|FIXED|0` as `Entities MissingInNew` (inside then-skipped structures); W1 adds their partners `myStruct|Field|buf|0` and `myClass|Field|buf|0` (`Entities ExtraInNew`) | `M` (unattributed; the old entity has the wrong name, so no old-side predicate pairs the two) |
| **Q32** (new) | A parameter whose name is a keyword that `IsId` rejects (`record AS DbRecord`) gets no name, ParamType 0 and type USUAL, and the SourceCode stops at the comma | XsParser ParseParameterList (:2534) | `DbRecord.prg:192` 5 | `M` (unattributed) |

Existing quirks newly attributed: Q5 for single-line DELEGATEs, popped namespaces and two END-less types (163 `A`; the file-wide NAMESPACE form only in the new fixture), Q19 with a trailing comment (244 `A`), Q3/Q12 for enum members (51 `A`).

### 8.2 Node shapes

- Task 2: abstract `TypeSyntax : ExpressionSyntax` and `NameSyntax : TypeSyntax`; type nodes (kinds 1300–1310) `PredefinedType`, `IdentifierName`, `GenericName` + `TypeArgumentList`, `QualifiedName`, `AliasQualifiedName`, `ArrayOfType`, `ArrayType` + `ArrayRankSpecifier`, `NullableType`, `PointerType`. Fields now `TypeSyntax` (8 nodes): `ParameterSyntax.Type`, `VariableDeclaratorSyntax.Type`, `FunctionDeclarationSyntax.ReturnType`, `MethodDeclarationSyntax.ReturnType`, `PropertyDeclarationSyntax.Type`, `ClassDeclarationSyntax.BaseType` (then replaced in Task 4), `ForeachStatementSyntax.Type`, `CastExpressionSyntax.Type`.
- Task 3: `NamespaceDeclarationSyntax` (kinds `NamespaceDeclaration` 1015, `FileScopedNamespaceDeclaration` 1016), `UsingDirectiveSyntax` (1017).
- Task 4: `ClassDeclarationSyntax` → `TypeDeclarationSyntax` (kinds `ClassDeclaration` 1004 kept, so the `… in ClassDeclaration` construct names stay; `RecordDeclaration` 1018, `StructureDeclaration` 1019, `InterfaceDeclaration` 1020), with `BaseTypes`/`Interfaces` lists, `TypeParameterList`, `ParameterList` (primary constructor), `ConstraintClauses`; type parameter and constraint nodes 1021–1026. The forked generator emits `GetSlotCount` for nodes with ≥ 15 slots (Ruling 3; `src/Compiler/src/Tools`, not `src/Roslyn`).
- Task 6: `EnumDeclarationSyntax`, `EnumMemberDeclarationSyntax`, `DelegateDeclarationSyntax` (1027–1029).

### 8.3 Goldens and fixtures

No existing IDE golden changed in W1: every regeneration (Tasks 2–6 and here) rewrote all goldens, and the previously committed ones came out byte-identical. New IDE fixtures with goldens: `types.prg`, `vo_types.prg` (T2), `namespaces.prg` (T3), `type_declarations.prg` (T4), `nested_types.prg`, `vo_classes.prg` (T5), `enums_delegates.prg`, `vo_classes_q29.prg` (T6), and in this task `namespace_filewide.prg` (a file-wide `NAMESPACE Fixture.FileWide` with a class and a function; carry item) plus the `Fixture.Popped` case in `namespaces.prg` (FUNCTION inside BEGIN NAMESPACE, then a class; carry item). Task 8's regeneration: 24 fixtures dumped with `DEVPATH=…\Artifacts\Shared\Debug\`; 22 goldens identical, `namespaces.old.json` changed, `namespace_filewide.old.json` new. `fixture-allowlist.json` 166 → 180: 8 Q26 entries (namespace END tokens and span, `AfterPop` namespace, `AfterPop` span as Q4 with Q26), 3 Q5 and 3 Q4 entries for `namespace_filewide.prg`, and the two `Fixture.Open` Q5 entries moved by 8 lines (old 27/502 → 35/627, new 31/573 → 39/698); `expected-unsupported.json` gained `namespace_filewide` (empty lists).

## 9. Cost

Release builds, `XSharp.Syntax.Bench.exe --all --net48 --seed 4711`, pinned to the P-cores, the two runs one after the other with nothing else running. Before: a scratch worktree at `e8e26de154` (W0 Ruling 3 pattern; the bootstrap compiler `Artifacts\bin\csc` copied in, the old-side DLLs taken from this branch's `Artifacts\Shared\Release` via `VsExternalDir`, since XsParser is unchanged), removed afterwards. After: `a619fda452`. Evidence `bench-before.json`, `bench-after.json`.

| Measurement | Before W1 (`e8e26de154`) | After W1 (`a619fda452`) |
|---|---:|---:|
| **net48 incremental p95 with `GetParseDiagnostics`, aggregate (Gate 0, limit 10 ms)** | 4.980 | **4.359** |
| net48 `WithChangedText` p50 / p95 | 0.160 / 2.110 | 0.164 / 2.015 |
| net48 edits over 10 ms (with diagnostics) of 2,000 | 54 | 53 |
| net48 per document, with diagnostics p95: concat-core / concat-vo | 4.677 / 6.526 | 3.664 / 8.131 |
| net9 per document, with diagnostics p95 (`incremental.perDocument`; before from `realConcatCore/Vo`): Core 10k / **VO 10k** (reported only) | 4.929 / 14.306 | 5.244 / **13.476** |
| net9 real-corpus 10k aggregate p95 / with diagnostics | 0.962 / 6.710 | 0.962 / 7.202 |
| **full parse new parser, net48 (ms)** | 3,264 | **3,165** |
| **lex + XsParser, net48, same run (ms)** | 10,840 | **10,293** |
| full parse new parser, net9 BenchmarkDotNet (ms) | 1,854 | 1,723 |
| ANTLR + transform, net9 (ms) | 74,257 | 72,293 |
| `codeAnalysisLoadMs` | 195.9 | 193.3 |
| net9 fallbackShare (largest files) | 0.008 | 0.007 |
| bench runtime (s) | 2,600 | 2,085 |

**Gate 0** (spec §2.1 item 3): incremental p95 4.36 ms < 10 ms; full parse 3,165 ms ≤ lex + XsParser 10,293 ms. **Pass** (Ruling 9 does not apply). The VO 10k document alone is above 10 ms with diagnostics on net9 (13.48 ms, before 14.31 ms); by the user decision of 2026-10-16 it is reported only and gets its own performance step before Gate 1.

In both runs `XsParserBaseline` reports one failed file for the lex + XsParser pass (`C431.prg`, NullReferenceException in XsParser); it is left out of both runs alike.

**Outcomes** (net48 keystroke runs, 2,000 edits; Task 7 renamed the class-member outcomes to `IncrementalMember*`): before IncrementalClassMember 1,259, Incremental 486, IncrementalClassMemberRange 195, IncrementalRange 41, PreprocessorTrivia 18, NoContainingEntity 1; after IncrementalMember 1,667, IncrementalMemberRange 214, Incremental 78, IncrementalRange 22, PreprocessorTrivia 18, NoContainingEntity 1. Edits inside namespaces, structures, interfaces and enums now take the member path instead of reparsing the whole top-level entity (Incremental 486 → 78).

## 10. Known gaps and deliberate deviations

### 10.1 `unexpected '.'` in Method/Local/Function (Task 2 Step 1)

None of the 242 diffs is a type position: 225 are explicit interface implementations (`METHOD IEnumerable.GetEnumerator`, W2), 10 FoxPro `LOCAL m.x`, 7 `...` varargs. Unchanged after W1 (242 / 20 files).

### 10.2 Known gaps

- Unbound generics `<,>`: in types the names are missing (XS1003), in expressions rejected.
- `o:Method<T>()` is not a generic call; no recursion-depth guard in nested generic parsing.
- `TUPLE` types (one corpus file, W5).
- `ARRAY OF` with a missing element type gives the type text `ARRAY<>`.
- Generic member declarations `METHOD M<T>`/`FUNCTION F<T>`: moved to W2 (Ruling 10, §11).

### 10.3 Deliberate deviations from XsParser

- Mismatched END kind in invalid code (`STRUCTURE S / CLASS C / END STRUCTURE`): the new parser ends S at C, XsParser keeps C nested.
- XsParser accepts IMPLEMENTS on an INTERFACE; the new parser makes it skipped tokens (as the grammar).
- Type-parameter attributes are left out of the TypeParameters text (W2).
- No fixture with two WHERE clauses without `NEW()`.
- `F(a < b, c > (d))` is read as a generic call (the C# rule).
- A bare `END` or `END xyz` closes an enum (Q30), and an enum member line without a name is not an entity.
- A single-line DELEGATE inside an END-less type does not end it (Ruling 7, as XsParser).

### 10.4 Incremental scan events

Task 5 added `TypeScanEvents`, which classifies the lines of the old and new member range for every reparse inside a type (enums included since Task 6). It was not timed in isolation (that needs instrumentation in the parser); its cost is inside the member-reparse outcome, which on net9 (20 largest files, 1,000 edits) went from IncrementalClassMember 391 edits, p50 0.138 / p95 1.494 / p95 without GC 0.706 ms to IncrementalMember 548 edits, p50 0.094 / p95 0.422 / p95 without GC 0.388 ms (max 14.7 → 15.7 ms). Outcome distribution: `TypeScanChanged` (new in Task 5) 0 in the after run, as in the Task 5 and Task 7 stress runs. A token-kind change on the first line of a container's first member still goes one level up (`EntityStartChanged`): 3 of the 1,000 net9 edits after W1 (p50 14.1 and 10.6 ms), 2 before.

## 11. Concerns and open follow-ups

1. **Generic member declarations are not parsed** (`METHOD GetValue<T>(…) AS T`, `FUNCTION AEval<T>(…)`, with `WHERE` clauses): 329 Unsupported diffs in 19 files (`unexpected '<' in MethodDeclaration` 138 / 15, `in FunctionDeclaration` 191 / 4), and the first diagnostic of 6 files. The plan's `'<'` row assigned all `<` positions to Task 2, which made the type positions nodes; the type-parameter list after a member name was not built. **Moved to W2 (members) by Ruling 10**: METHOD/FUNCTION/PROCEDURE/CONSTRUCTOR with type parameters and WHERE clauses; the U lines stay in the baseline until then.
2. **Constructor `AS VOID`** (`XSharp.g4:499` `(AS VOID)?`) is not accepted by `ParseConstructor`: `XSharp.Rdd.Tests/TestDBF.prg:737` `CONSTRUCTOR(stream AS System.IO.Stream, …, shared AS LOGIC) AS VOID` gives an `M` line (`sourceCode` without `AS VOID`) and skipped tokens. Pre-existing (not a W1 construct), exposed because the nested class is parsed now; needs a node slot, so not fixed here. **Ruling 11**: the line stays an accepted `unattributed` `M` line and the construct moves to W2 (constructors).
3. Gate 0 passes (§9); the VO 10k per-document p95 (13.48 ms with diagnostics, net9) stays above 10 ms and goes to the performance step before Gate 1 (user decision 2026-10-16).
4. The remaining non-quirk causes (§4.2) belong to W2–W5; `unattributed` known residue (310) as in R2.
5. Deferred minors of the wave are in the ledger (`progress.md`).

## 12. Test suite

`dotnet test Artifacts\bin\XSharpSyntax.Tests\Debug\net9.0\XSharp.Syntax.Tests.dll`, pinned to the P-cores:

| State | Tests | Failed | Test time (VSTest) | Wall |
|---|---:|---:|---:|---:|
| W0 report | 8,936 | 0 | 2 min | 2 m 4 s |
| Before W1 (`e8e26de154`, scratch worktree) | 8,938 | 2 ¹ | 1 m 59 s | 123.3 s |
| **After W1** (`a619fda452` + Task 8 changes) | **9,096** | **0** | **2 m 1 s** | 124.2 s |
| After fix round 1 (`651e3d5cbd` + fix) | 9,097 | 0 | 2 m | |

¹ `IdeGoldenTests.Goldens_AreFresh` and `Dump_IsDeterministic`: environment only. They start `XsParserBaseline dump` with `DEVPATH=<root>\Artifacts\Shared\Debug\`, which the scratch worktree does not have (it took the old side via `VsExternalDir`), so the dump refuses the GAC copy. The time is still comparable.

## 13. Final fix wave

Fixes of the whole-branch review (`.superpowers/sdd/2026-10-16-parser-phase1-sp2-w1/final-fix-findings.md`, details in `final-fix-report.md` there), on `17ffd8401a` plus the working tree.

- **Corpus** (oracle on, committed baseline, unpinned): exit 0, 2,358 files, crashes 0; Unsupported 70,458, Allowlisted 56,259, Mismatch 3,081, Oracle C1 1,206 (V lines); baseline new 0, changed 0, fixed 0, unsupported +0/−0; A lines new 0, changed 0, fixed 0. Causes unchanged (attributes 1,208, cascade 1,089, unattributed 333, Q3/Q12 147, if-contains 135, member-kind 64, Q22 28, Q26 24, Q24 18, Q23 12, if-region 12, Q27 8, Q28 3). `jq -c '.diffs, .oracle'` of the run has the same MD5 as the evidence `report.json.gz` (`12b9d227748d14e2a4ceb67a498e3c99`), so the baseline, `accepted-files.tsv` and the evidence files stay as they are; no file accepted. The attribute line above an END line (item 4), the narrowed Q26 `namespace` rule (item 6) and the generic argument text (item 9, Q33) do not occur in the corpus.
- **New quirk Q33**: XsParser writes the generic arguments of a type as raw token texts (`ParseTypeSuffix`, the `<` branch, XsParser.prg:2776-2784), so `List<INT?>` stays `List<INT?>` and `List<INT PTR>` becomes `List<INTPTR>`, while `INT?` alone is `Nullable<INT>` and `INT PTR` keeps its blank (`ParseTypeName`). The adapter writes every argument as a type (R18). Fixture: `FUNCTION NestedSuffixes` in `IdeFixtures/types.prg` (golden regenerated; only `types.old.json` changed), four `fixture-allowlist.json` entries naming Q33. No corpus occurrence, so no cause rule.
- **Incremental**: a reparse whose members do not cover the whole range is `EntityEndMismatch` (Critical, text was dropped at a container end). Stress `--stress 100000 --seed 11` with the W1 specials: 0 mismatches; top-level outcomes as before W1 apart from the new specials, `TypeScanChanged` 89 member attempts (the stress prints the member-attempt distribution now). Reviewer fuzz harness over the W1 fixtures: 6 seeds × 34,000 edits, 0 mismatches (`TypeScanChanged` 444–531 per seed).
- **Test suite**: 9,108 tests, 0 failed (fix round 1: 9,097).

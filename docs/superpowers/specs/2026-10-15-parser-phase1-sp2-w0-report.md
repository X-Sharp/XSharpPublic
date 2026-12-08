# Phase 1 SP2 W0 Report: `#if` in IDE Mode and Oracle C1

| | |
|---|---|
| **Status** | Wave report of W0 (spec §3, §4.4), plan Task 8 |
| **Date** | 2026-10-15 |
| **Spec** | `2026-10-14-parser-phase1-sp2-grammar-gaps-design.md` (§3 W0, §4.4 wave procedure) |
| **Plan** | `docs/superpowers/plans/2026-10-14-parser-phase1-sp2-w0.md` (commit `9dc5703bc6`, amended in `c5688f1b16`) |
| **Basis** | report 2, `2026-10-13-parser-phase1-diff-report-2.md` (cited as R2) |
| **Branch** | `feature/parser-phase1-diff`, measured commit `6eb2133230`; the only working-tree change during the runs was `baseline.tsv` |
| **Corpus** | Core/VO, 2,358 files (unchanged since R1) |
| **Old side** | `Artifacts\Shared\Debug\XSharp.VSParser.dll` (2026-10-14 19:00:47) and `XSharp.CodeModel.dll` (19:00:50), built from this branch in Task 2's fix round (Ruling 5); `dump-info.json` of every run shows these two paths, no GAC copy. Not rebuilt in Task 8 |
| **Evidence** | `phase1-evidence/sp2-w0/`: `report.json.gz` (gzipped `report.json` of the final plain run), `report.md` of the same run, `self-check.md`; `bench-before.json`, `bench-after.json`, `bench-after-light.json` (Task 4, 4c) |

## 1. Result

**The IDE mode of the new parser now evaluates `#if`, and every run checks ANTLR against the new parser (oracle C1). The final run with the oracle exits 0 against the updated baseline, with zero crashes.**

| Run | Unsupported | Allowlisted | Mismatch | V lines | Crash | Exit |
|---|---:|---:|---:|---:|---:|---:|
| Before W0 (R2 final, `2c4d9400c8`; the same numbers at `6eb2133230` before Task 8's update) | 79,276 | 48,460 | 12,105 | – | 0 | 0 |
| **After W0** (final plain run, `6eb2133230` + new baseline) | **78,940** | **48,519** | **10,831** | **1,460** | **0** | **0** |
| Change | −336 | +59 | −1,274 | +1,460 | 0 | |

- **`#if` diffs fixed**: 775 of the 785 `if-region` mismatches and 552 `cascade` mismatches that excluded code had caused are gone (§3). The rest: 10 `if-region` (§3.3) and 111 `if-contains`, 59 of them new: 51 are Q20 (17 elements × 3 span fields; XsParser runs an entity's end over a following excluded region, §4), the other 8 are `Entities MissingInNew (Global Scope)` lines of files that lie entirely in a false `#ifdef` (§4.2; their cause in `report.json` is also `if-contains`).
- **Accepted** (§4): 71 new and 3 changed `M` entries, 24 new frozen `A` entries and 1 unsupported+ count, in 34 files, each file accepted with `--accept <file>` after review. None of them is a new-parser error.
- **Oracle start set** (§5): 1,460 files where ANTLR and the new parser disagree: 1,446 "ANTLR ok, new error" (grammar gaps; in 646 of them the first unsupported entity is a plain `USING`, without `USING x := y` and `#using`; counting those too, `USING` is the first diagnostic of 690 files, §5.1) and 14 "ANTLR error, new ok" (all `PRIVATE`/`PUBLIC` memvar statements). Taken over with `--accept "**"` as the starting set; the oracle allowlist stays empty.
- **Cost** (§6): the stop rule passes after the plan amendment (light preprocessor mode, include cache, reuse of disabled regions): net48 incremental p95 with diagnostics 6.48 ms (limit 10, before W0 3.71), full parse net48 5,542 ms vs lex + XsParser 10,686 ms. Open: the VO 10k document alone has p95 13.6 ms; `XSharp.CodeAnalysis` load 119.7 → 198.6 ms.

## 2. Runs

Commands from the repository root, all pinned to the P-cores (`cmd /c "start "" /affinity FFFF /b /wait <exe> <args>"`), output in the session scratchpad. Build: `msbuild src\XSharpSyntax.slnx -restore -p:Configuration=Debug -p:Platform=AnyCPU` (exit 0, no change in `XSharpCodeAnalysis\Generated`).

| Run | Command | Unsupported | Allowlisted | Mismatch | Baseline result | Exit | Wall |
|---|---|---:|---:|---:|---|---:|---:|
| self | `--self-check` | 0 | 0 | 0 | 0 differences | 0 | 159.4 s |
| w0-plain | `--no-oracle` | 78,940 | 48,519 | 10,831 | M new 71, changed 3, fixed 1,345; A new 24, fixed 3; unsupported +1/−73 | 1 | 444.8 s |
| w0-update | `--no-oracle --update-baseline` | 78,940 | 48,519 | 10,831 | fixed and lowered counts taken over | 1 | 429.6 s |
| w0-acc-1…34 | `--no-oracle --update-baseline --files <f> --accept <f>`, one run per reviewed file (§4) | | | | each: new 0, changed 0 after the update | 0 | ~1 s each |
| w0-plain2 | `--no-oracle` | 78,940 | 48,519 | 10,831 | all 0 | 0 | 437.3 s |
| w0-oracle | (default, oracle on) | 78,940 | 48,519 | 10,831 | M/A/U all 0; V new 1,460 | 1 | 589.3 s |
| w0-oracle-acc | `--update-baseline --accept "**"` | 78,940 | 48,519 | 10,831 | 1,460 V lines added | 0 | 673.0 s |
| **final-tn (evidence)** | (default, 16 threads) | 78,940 | 48,519 | 10,831 | all 0, V new/changed/fixed 0 | 0 | 781.9 s |
| final-t1 | `--threads 1` | 78,940 | 48,519 | 10,831 | all 0 | 0 | 915.3 s |

The exit code is the one in `report.md` ("Exit code"): `start /wait` does not pass the runner's exit code on to the calling shell. Before accepting the oracle start set, `w0-oracle`'s `report.md` showed `M`/`A` new 0, changed 0 and unsupported+ 0 (only the 1,460 `V` lines were new).

**Thread check** (plan Step 4): `jq -c '.diffs, .oracle' report.json` of final-tn and final-t1: identical (MD5 `1379df42cd96bfdceafcfd6131b599e3` for both), and `diff -rq` of the two `new\` folders is empty. Both exit 0 with 0 crashes (old 0, new 0, comparer 0, oracle 0). The wall times with the oracle are longer than the plain runs: the oracle lexes, preprocesses and parses every file twice more (ANTLR and the new parser in compiler mode).

`baseline.tsv` after W0: 22,380 lines (header, 2,358 `F`, 10,831 `M` (was 12,105), 3,086 `A` (3,065), 4,644 `U` (4,708; counts sum to 78,940), 1,460 `V`), UTF-8 without BOM, LF. `git diff --numstat`: 1,568 added, 1,425 removed.

## 3. Fixed `#if` diffs

### 3.1 Mismatches by cause

| Cause | Before W0 | After W0 | Fixed | New |
|---|---:|---:|---:|---:|
| cascade | 9,446 | 8,906 | 552 | 12 |
| attributes | 1,096 | 1,096 | | |
| if-region | 785 | 10 | 775 | |
| unattributed | 471 | 453 | 18 | |
| enum | 111 | 111 | | |
| if-contains | 52 | 111 | | 59 ¹ |
| xsparser:Q3/Q12 | 90 | 90 | | |
| member-kind | 54 | 54 | | |
| **Total** | **12,105** | **10,831** | **1,345** | **71** |

¹ 51 Q20 lines (17 elements × `span.endLine`/`endColumn`/`stop`) and 8 `Entities MissingInNew |Namespace|(Global Scope)|0` lines (files entirely in a false `#ifdef`, §4.2), both with the cause `if-contains`.

The causes of the fixed entries come from R2's `report.json` (`diff-run-2/report.json.gz`), joined on the identity (path, area, rule, key, field). The 3 changed entries keep their cause (2 `xsparser:Q3/Q12`, 1 `if-region`).

### 3.2 Where the fixes are

1,345 `M` lines in 80 files, 78 under `src/Runtime` and 2 compiler tests (`C484.prg` 1, `C517.prg` 2, if-region). Largest: `xOleObject.prg` and `OleObject.prg` (80 + 28 and 79 + 28, cascade + if-region: an `#ifdef` with two alternative class headers), `SharedFileStream.prg` (78 if-region, two `XsWin32FileStream` classes in `#ifdef NET6_0_OR_GREATER … #else`), `FlexFile/Index.prg` (60 + 30), `XP Theme Support.prg` (57), `FormattedString.prg` (49), `FlexArea.prg` (43), `FlexFile/Cache.prg` (41 + 19), `ErrorDialog.prg` (38). In addition 3 frozen `A` lines are fixed (`Support/Temp.prg` `__ShowLastError`: the new end no longer differs), 73 unsupported counts went down (−336 diffs: code in excluded branches is no longer parsed), and 59 more diffs are allowlisted because the entities in question are now matched by the existing entries.

### 3.3 What is left of `if-region` (10)

- `SharedFileStream.prg` `GetFileSizeEx` (7: span, `customAttributes`, `sourceCode`): an attributed `EXTERN` method; attributes are W2.
- `SharedFileStream.prg` `XsWin32FileStream` `xmlComments`/`startOfXmlComments` (2): Q21, §4.
- `FlexArea.prg` `DELETED_DATA` (1, MissingInNew): `INTERNAL CONST` fields are a grammar gap (its three siblings are Unsupported); this one is attributed to `if-region` because it is the last line of the `#else` branch.

## 4. Accepted entries

Every new, changed and unsupported+ entry of `w0-plain` was reviewed against the source. None is a new-parser error; in each case the new side gives the active code only, and the old side's value comes from excluded code or from an XsParser convention. Each file was accepted alone (`--files <f> --update-baseline --accept <f> --no-oracle`).

### 4.1 New quirks

This report extends the quirk catalogue of R1 appendix B (`2026-10-12-parser-phase1-diff-report-1.md`), as updated in R2 §8, with Q20 and Q21.

| Quirk | Description | Evidence |
|---|---|---|
| **Q20** (named in Task 2's fixture `if_regions.prg`) | XsParser ends an entity that an excluded `#if` region follows at the last default-channel token before the next active entity. The preprocessor leaves the line-ending EOS of excluded lines on the default channel, so the end is the EOS of the last excluded line (or the `#endif` line). The new side ends the entity at its own last statement. | old `endLine` is the last line of the excluded region in all 25 elements below; the new end is the last active statement before `#if…`/`#ifdef` |
| **Q21** (new) | A `///` doc comment before an `#ifdef … #else` region is lost for the entity in the active branch: XsParser drops it, the new side attaches it across the disabled text (`SharedFileStream.prg` line 13 → class at line 83). | old `xmlComments` empty, new `<include … path="doc/XsWin32FileStream/*" />` |

No existing `when` predicate expresses Q20 (`containsIfRegion` is a new-parser cause and cannot be allowlisted), so the Q20 `M` lines stay in the baseline; a predicate "old stop inside excluded code" is a W5 candidate (§8).

### 4.2 Accepted per file

| Files | Entries | Reason |
|---|---|---|
| `VOSdkTyped/…/Drawing/FormattedTextObject.prg`, `LineObject.prg`, `TextObject.prg`; `VOSDK/…/GUI_Classes_SDK/DataBrowser.prg`, `DialogWindow.prg` (3 functions), `DocApp.prg`, `FormattedString.prg`, `ShellWindow.prg` (2), `StandardDialog.prg`, `TopAppWindow.prg`, `WindApp.prg`; `XSharp.Rdd/DbfCdx/CdxOrderBag.prg`, `DbfCdx/Pages/CdxBranchPage.prg`, `FlexFile/FlexArea.prg` | 51 `M` new (17 elements × `span.endLine`/`endColumn`/`stop`), cause `if-contains` | Q20: the excluded regions are `DONOTINCLUDE`, `__VULCAN__` (delegates and `GetFunctionPointer` code), `CHECKVERSIONS`, `TESTCDX`, `DELETEDBLOCKS`. Before W0 the new parser parsed that code as well and its end agreed with the old one by accident |
| `VOSdkTyped/…/Drawing/EllipseObject.prg`, `PieObject.prg`, `RectangleObject.prg` | 9 `A` new (allowlist entries 44/49/54, Q3/Q12 last member) | Q20 combined with Q3/Q12: the last active constructor of the class; old ends at the `#endif` line before `END CLASS` |
| `VOSDK/…/Control.prg`, `DialogWindow.prg` (`ShowModal`), `ListView.prg`, `Printer.prg`, `TreeView.prg` | 15 `A` new (entries 58–60, Q4) | Q20 combined with Q4: the last member of a class, followed by an excluded `#ifdef __VULCAN__` region and a top-level entity |
| `VOSdkTyped/…/Ole/xOle Defines.prg`; `XSharp.RT/Types/MessageBox.prg`; `XSharp.Rdd/Dbf/DbfNsx.prg`, `DbfSmt.prg`; `FlexFile/Cache.prg`, `Index.prg`, `LengthIndex.prg`, `LocationIndex.prg` | 8 `M` new, `Entities MissingInNew |Namespace|(Global Scope)|0` | The whole file is in a false `#ifdef` (`DONOTINCLUDE`, `NET5_0_OR_GREATER`, `COMPLETED`, …). XsParser adds a `(Global Scope)` pseudo entity to a file without entities (`XsParser.prg:437-446`); the adapter does not. Same class as the three `M` lines R2 already has (`PrinterEvents.prg`, `xOleControl.prg`, `XObject.prg`) |
| `XSharp.XPP/Types/Abstract.prg`, `DataObject.prg` | 12 `M` new (cascade, `Locals ExtraInNew XSharp|Method|NoMethod|0|…`) | `#ifdef DOC` holds an alternative `NoMethod` header. The excluded header is gone, so the new side's `NoMethod|1` became `NoMethod|0`; the same locals were `ExtraInNew` under `|1` before (fixed). The class-name cascade (`XSharp` vs `Abstract`, W1) remains |
| `VOSdkTyped/…/Controls/AnimationControl.prg` | 2 `M` changed (`Assign FileSpec` `span.stop` 1922 → 1920, `endColumn` 10 → 8) | The excluded methods after it are gone, so `FileSpec` is now the last member, and the new side ends it like every last member (at `RETURN`, without the line end; cf. `TabSize` in `FormattedTextObject.prg`). Old: Q3/Q12, to the `#endif` |
| `XSharp.Core/Types/SharedFileStream.prg` | 1 `M` changed (`XsWin32FileStream` `xmlComments`) | Q21. Before W0 the new side attached the long doc comment of the excluded `NET6` class |
| `VOSDK/Source/SharedSource/SDKAssemblyinfo.prg` | unsupported+ (`entity: attributes` 1 → 3) | The `[assembly: SecurityRulesAttribute …]` inside `#ifdef __CLR4__` ends at its own line in the new side; the old end is at the start of the line after the trailing `#endif` at the end of the file (the Q3/Q12 extension of the last entity; no excluded region follows, so this is not Q20). Attributes are a W2 gap |

No allowlist entry was added or changed (`allowlist.json` unchanged).

## 5. Oracle start set

`w0-oracle` (identical in final-tn), 2,358 files:

| ANTLR | New parser | Files |
|---|---|---:|
| ok | ok | 780 |
| ok | error | 1,446 |
| error | ok | 14 |
| error | error | 118 |

Disagreements 1,460 = `V` lines; allowlisted 0 (`oracle-allowlist.json` stays `[]`). First-error ordinals: equal 42, different 76 (both of the 118 error/error files), one side only 1,460.

### 5.1 By the new parser's first diagnostic (1,446 "ANTLR ok, new error")

The runner records only the ordinal of the first error, not the diagnostic. The first diagnostic was taken with a throw-away harness in the scratchpad that calls the same code as `XsOracle.Check` (its `Preprocess`, `XsSyntaxTree.ParseTokens(…, XsParseMode.Compiler)`, `GetParseDiagnostics()[0]`) over the 1,460 files; it found a diagnostic in exactly the 1,446 files the oracle reports. Grouped by the construct (the entity keyword for XS9002, the token for XS1073, the message for XS1003):

| Construct of the first diagnostic | Files | Wave |
|---|---:|---|
| XS9002 entity `USING` (plus `USING x := y` 21, `#using` 23) | 690 | W1 |
| XS9002 entity `DEFINE` | 108 | W3 |
| XS9002 entity `VOSTRUCT` (plus `UNION` 1) | 90 | W3 |
| XS1003 `'identifier' expected` | 89 | W4/W5 (statement and expression gaps) |
| XS9002 entity `BEGIN NAMESPACE` | 67 | W1 |
| XS9002 entity `GLOBAL` (plus `STATIC GLOBAL` 1) | 64 | W3 |
| XS1073 unexpected `[` (attribute) | 53 | W2 |
| XS1073 unexpected `VAR` | 37 | W4 |
| XS9002 entity `PROPERTY` (multi-line or indexed) | 28 | W2 |
| XS9002 entity `_DLL` | 23 | W3 |
| XS9002 entity `ENUM` / `INTERFACE` | 21 / 21 | W1 |
| XS1003 `')' expected` | 21 | W5 |
| XS9002 entity `DESTRUCTOR` | 15 | W2 |
| XS9002 entity `STRUCTURE` / `DELEGATE` | 12 / 10 | W1 |
| XS1073 unexpected `(` (primary constructor and others) | 7 | W5 |
| XS1003 `'TO' expected` | 7 | W4 |
| XS1073 unexpected generic `<…>` / `OF` (8 different spellings) | 14 | W1 |
| XS9002 entity `EVENT` / `OPERATOR` | 5 / 3 | W2 |
| the rest, 1–4 files per construct (e.g. `IMPLEMENTS` 4, `=>` 4, `_INIT1`/`_INIT3`/`INIT2`/`INIT3` 6, `AS` 3, `?:` 3, `{…}` literals 3, a dotted class or namespace name, `MEMVAR` 2, `FIELD`, `RECORD`, XS1003 `'END CLASS'` and `'|'`) | 61 | W1–W5 |
| **Total** | **1,446** | |

By message ID: XS9002 1,164, XS1073 163, XS1003 119.

The `USING` row counts every file whose first diagnostic is a `USING` entity, 690 = 646 plain `USING` + 21 `USING x := y` + 23 `#using`; §1's 646 is the plain `USING` alone.

### 5.2 "ANTLR error, new ok" (14)

`C697`, `C703`, `C704`, `C707`, `C770`, `C793`, `C802`, `C810`, `C813`, `C814`, `C865`, `C873`, `C902b`, `R842` (all `src/CompilerTests/Applications`). Every one contains `PRIVATE`/`PUBLIC` memvar statements; in `C697` ANTLR's first error is token 7, the `PRIVATE` of `FUNCTION Start() AS VOID` / `PRIVATE pr`. The oracle parses with the dialect's default options (`XsIdeAdapter.ParseOptionsFor`), without the projects' `/memvar`, so ANTLR rejects the statements; the new parser treats them as opaque statements, which are no diagnostics (plan Task 5). They stay as `V` lines until W4 (memvar statements) and the option question are settled.

### 5.3 "ANTLR error, new error" (118)

88 in `src/CompilerTests/Applications` (mostly tests of compiler errors), 26 in `XSharp.VFP.Tests`, 2 `MacroCompiler.Example`, 1 `VOSDK`, 1 `XSharp.VFP.UI`. They agree on the verdict; the ordinal is equal in 42 and different in 76 (reported only, not gated).

## 6. Cost (Task 4, 4c)

Release builds, `--all --net48 --seed 4711`, pinned to the P-cores (task reports `task-4-report.md`, `task-4c-report.md`; evidence `bench-*.json`).

| Measurement | Before W0 (`9dc5703bc6`) | Task 4 (full preprocessor) | After W0 (light mode, `a03d42a094`) |
|---|---:|---:|---:|
| net48 incremental p95 with `GetParseDiagnostics` (limit 10 ms) | 3.709 | 94.096 | **6.483** |
| net48 incremental `WithChangedText` p50 / p95 | 0.142 / 1.811 | 0.204 / 93.197 | 0.202 / 2.272 |
| full parse new parser, net48 (ms) | 2,423 | 18,237 | **5,542** |
| lex + XsParser, net48, same run (ms) | 10,616 | 10,019 | 10,686 |
| full parse new parser, net9 BDN (ms) | 1,233 | 12,284 | 1,602 |
| lexer only, net9 (ms) | 864 | 958 | 871 |
| `RangeContainsPreprocessor` fallbacks of 2,000 edits | – | 145 | 0 |
| net9 fallbackShare | 0.0025 | 0.0815 | 0.0095 |
| `codeAnalysisLoadMs` | 119.7 | 199.9 | 198.6 |

Task 4 tripped the stop rule on both criteria; the user decided on a light preprocessor mode with an include cache and the reuse of disabled regions (plan amendment `c5688f1b16`, Tasks 4a–4c). Task 4c passes both criteria.

## 7. Rulings and deviations

**Deviations from the plan as first written:**

- **Plan amendment** (`c5688f1b16`): Tasks 4a–4c, after Task 4's stop rule. 4a: conditionals-only preprocessor mode for IDE parses (directives, defines and includes; no UDC expansion), with a cache of the define state an include produces (Ruling 10). 4b: an edit that touches neither disabled text nor directive lines reuses the old tree's disabled regions instead of a full reparse; this replaced Task 3's `RangeContainsPreprocessor` fallback in practice (145 → 0 fallbacks).
- **`RangeContainsPreprocessor`**: the brief's "any preprocessor line in the range → full reparse" was stricter than spec §3.1; Ruling 9 narrowed it to disabled text plus changed directive lines, and 4b reuses disabled regions.
- **Snapshot rule of Task 2**: the preprocessor also changes lexer tokens for UDC and TEXT handling, so IDE mode records `(Type, Channel)` of every token before preprocessing and restores both afterwards, except that a token moved to `DEFOUTCHANNEL` stays there. The spec only said "the output is discarded".
- **Separate `oracle-allowlist.json`** instead of a section in `allowlist.json` (spec §3.2): the existing file is a bare JSON array.
- **Q20 kept as `M` lines** (plan Task 8 Step 2 asked for a quirk/allowlist `when` entry): no predicate expresses Q20, so its `M` lines stay in the baseline, with the new-parser cause `if-contains`; the predicate is a W5 candidate (§8 item 5).

**Rulings 1–16** (ledger `progress.md`):

| # | Ruling |
|---|---|
| 1 | The controller commits; implementers do not run `git commit`. |
| 2 | The oracle-gap fixture uses the Core dialect (`_DLL` gap), with a golden like every IDE fixture. |
| 3 | Task 4 builds the "before" state in a temporary worktree in the scratchpad, removed afterwards. |
| 4 | Task 2 committed with 8 failing random-edit cases (Task 3's gap). |
| 5 | `XsParserBaseline` selects the 3-parameter `ParseText` overload by type; old side rebuilt, XsParser unchanged. |
| 6 | Preprocessor flag `markInactiveCode` also guards the `.ppo` deletion. |
| 7 | Path-less parses evaluate `#if` on net48 too (`GetDirectoryName("")` throws there). |
| 8 | `IncludeFiles` lost after `ParseIncremental`: fixed in Task 3. |
| 9 | Full reparse only for disabled text or changed directive lines (spec over brief). |
| 10 | Light-mode include cache keyed by resolved path, write time and input define state. |
| 11 | Thread-safe one-time initialisation of the embedded headers. |
| 12 | A failed nested include makes recordings uncacheable; a new file that shadows a nested include from an earlier search folder is a known limitation of the cache (stale `#if` marking until the including header changes or a restart). |
| 13 | W0 continues although the VO 10k document alone is above 10 ms (aggregate rule passes). |
| 14 | The oracle's SLL pass catches only `ParseCanceledException`; other exceptions become Crash diffs. |
| 15 | V lines of removed files are dropped; crash-excluded files keep their V line. |
| 16 | In an oracle run, an orphaned V line (no `F` line, not in the run, covered by it) counts as removed. |

**Changed goldens**: no existing golden changed. New IDE fixtures `if_regions.prg` and `oracle_gap.prg` with their `.old.json` goldens; `expected-unsupported.json` gained their entries (`oracle_gap`: `|VODLL|Beep|0 MissingInNew`); `fixture-allowlist.json` gained 9 entries for `if_regions.prg` (Q6 `#define` end ×3, Q20 ×3, Q4 ×3).

## 8. Open follow-ups

1. **Per-document latency**: the VO 10k document alone has net48 p95 13.6 ms with diagnostics (aggregate 6.48 ms passes; before W0 the aggregate was 3.71 ms). Gate 1 criterion 2 may need another performance step. User decision of 2026-10-16: the per-document latency gets its own performance step before Gate 1, not inside W1.
2. **Load time**: `XSharp.CodeAnalysis` load + first parse 119.7 → 198.6 ms (includes the first preprocessor run with the standard header).
3. **Flaky test** `MeasurementsTests.Measurements_ProduceAllFields` (fixed in the final fix wave): the negative retained memory came from the include cache, not from parallel test classes. Every IDE parse now runs the preprocessor, whose constructor (`PPIncludeFile.ClearOldIncludes()`) evicts every cached include not used in the last 60 s; when the memory phase started more than 60 s after the last include use, the first measured parse evicted a cache filled earlier and after − before went negative. `Measurements.RetainedBytesNewParser` now parses the files once before taking `before`, so the figure is the trees only, caches excluded.
4. **Light-mode cache shadowing** (Ruling 12): documented limitation.
5. **Q20 predicate**: "old stop inside excluded code" would allowlist the 51 + 24 Q20 diffs and make the `A` entries independent of Q3/Q12/Q4 (W5).
6. **`(Global Scope)` pseudo entity**: 11 `M` lines; the adapter could add it for files without entities.
7. **Oracle options**: the 14 memvar files (§5.2) need the projects' `/memvar` option or an oracle-allowlist entry. In compiler mode the new parser accepts `PRIVATE`/`PUBLIC` regardless of `HasMemVars`, so W4 must also decide whether the new parser honours the option. User decision of 2026-10-16: the oracle options are decided in W4, together with `HasMemVars` in the new parser, not before W1.
8. Deferred minors of the wave are listed in the ledger (`progress.md`).

## 9. Test suite

`dotnet test Artifacts\bin\XSharpSyntax.Tests\Debug\net9.0\XSharp.Syntax.Tests.dll`, pinned to the P-cores: 8,936 passed, 0 failed, 0 skipped; test time 2 min (VSTest), 2 m 4 s wall for the command. R2 §11: 8,831 tests in 1.8 min.

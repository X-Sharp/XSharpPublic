# Dialects Sub-project 2 Report: FoxPro in the New Parser

| | |
|---|---|
| **Status** | Wave report; sections W0 (plan Tasks 1 and 2), W2 (plan Task 10: gate run, Gate 0; W2.8 the final review's fix wave) and W3 (Task 11: VS enablement, check list; user check pending) |
| **Date** | 2026-11-04 |
| **Spec** | `2026-11-04-parser-dialects-2-foxpro-design.md` (§2 W0, §1.2) |
| **Plan** | `docs/superpowers/plans/2026-11-04-parser-dialects-2-foxpro.md` (commit `e07283f402`) |
| **Branch** | `feature/parser-phase1-diff`; W0 code `b16f311465`, baseline `4472035b23` |
| **Corpus** | `core-vo`, 2,356 files: Core 1,588, VO 600, XPP 32, Harbour 4, FoxPro 132 |
| **Old side** | `Artifacts\Shared\Debug\XSharp.VSParser.dll` (2026-11-04 11:09:02), `XSharp.CodeModel.dll` (2026-11-04 10:13:01), per `dump-info.json`; not rebuilt |

## W0. FoxPro parse dialect, project options, start point

### W0.1 What changed

- `CorpusFiles.DialectFor` returns `FoxPro` for a file whose project dialect is FoxPro (viproj or xsproj, ignoring case). New
  `CorpusFiles.OptionValuesFor(path)`: for a FoxPro file `dialect:FoxPro` plus the parse-relevant switches its project sets
  (`memvar±`, `allowdot±`, `nostddefs±`); for every other file nothing, so Core/VO/XPP/Harbour parse exactly as before.
- All sides get the dialect and the same option values:
  - old side: the option columns of the corpus list (`XsParserBaseline` gives them to the file's stub project,
    `XParseOptions.FromVsValues`); `--write-lists` writes the same columns into `corpus-list.txt`;
  - new side: `IdeOptions.VsValues` (new) into `XsIdeAdapter.ParseOptionsFor(dialect, vsValues)` (new overload; without values
    it is the old one-argument result, with values it maps them as the VS facade does, `XsIdeDocument.MapOptions`, the
    dialect argument deciding over a `dialect:` value);
  - oracle: new `XsOracle.Check(text, path, dialect, vsValues)`, which the runner's default oracle uses for repo corpus files;
  - `OldFacts.ScanPreprocessedLines` (`PreprocessedText`) and the test-side `Corpus.OptionsFor` / `AdapterOutputTests.OptionsFor`
    as well;
  - VS path: `XsIdeDocument.MapOptions` already maps every VsValues switch (`memvar+` included), so `IdeParseOptions` needed no
    new flag.
- `XsIdeAdapter.DialectOf` / `CanonicalDialect` accept FoxPro; the standard-header word caches are keyed `FoxPro`
  (`FoxProCmd.xh` with `FoxProSql.xh`; `FoxProSet.xh` comes through `set.xh` for every dialect). Checked by test: `SCATTER`
  (FoxProCmd.xh) and `ALTER` (FoxProSql.xh) are FoxPro command words, `SCATTER` is not a Core one. `USE` is a word of
  `dbcmd.xh` for every dialect, so it cannot tell the dialects apart.
- `CorpusScope`: the foreign project-dialect list is empty.
- Not changed: `XsIdeDocument.Supports` (Core, VO, XPP, Harbour), `BenchCorpus.DialectFor` (Gate 0 stays comparable).
- Old side check: `C771.prg` dumped with `dialect:FoxPro memvar+ allowdot+ nostddefs-` gives the class `MYCLASS` with
  `"classType":"FoxPro"`; with `dialect:Core` the dump has no class at all.
- Also fixed: `Corpus.cs` did not compile at the start head (`e02abc8c33` moved the space into `newConcurrentDictionary`);
  the W0 code commit restores it.

### W0.2 Project options

The options of the 95 FoxPro CompilerTests applications ("xSharp Tests30.viproj" General Options, 96 corpus files) and the two
FoxPro runtime projects (`XSharp.VFP.Tests` 35 files, `XSharp.VFP.UI.Tests` 1 file):

| Option | Changes parsing? | Carried | Apps with it on (of 95) | Runtime projects |
|---|---|---|---:|---|
| `MemVar` (`/memvar`) | yes: MemVars gates `foxmemvardecl` (XSharp.g4:601) and the new parser's memvar statements | yes, `memvar±` | 49 | both on |
| `AllowDotOption` (`/allowdot`) | yes: the lexer's keyword check before a dot (`XSharpLexerCode.cs:2018`) | yes, `allowdot±` | 80 | both on |
| `IgnoreStdDefs` (`/nostddefs`) | yes: the standard header (FoxProCmd.xh, …) is left out | yes, `nostddefs±` | 3 (R758, R829, R846) | both off |
| `Undeclared` (`/undeclared`) | no (binder; `#pragma` only in the preprocessor) | no | 26 | both off |
| `FOX1` (`/fox1`) | no | no | 8 | not set |
| `FOX2` (`/fox2`) | no (`XSharpParseOptions.fox2` is not read by lexer or parser) | no | 23 | both on |
| `NamedArgs`, `ModernSyntax`, `VO8`, `ZeroArrays` | would (named arguments, lexer, preprocessor) | no | 0 each | not set / off |
| Switches lines (`/nowarn:…`, `/ppo`, `/vo9+`, `/fox1-`, `/fox3+`, `/nothisform+`, `/allowdot`) | no (`/allowdot` in R823 repeats `AllowDotOption=1`) | no | 20 apps | none |
| Defines (`DEBUG`, `TRACE`, `NOASSERT` of the xsproj) | could (`#ifndef NOASSERT` around `ASSERT` in FoxProCmd.xh) | no: no corpus file of any dialect gets defines | – | both set them |

Option sets in the corpus (files): `memvar+ allowdot+ nostddefs-` 81, `memvar- allowdot+ nostddefs-` 33,
`memvar- allowdot- nostddefs-` 12, `memvar+ allowdot- nostddefs-` 3, `memvar+ allowdot+ nostddefs+` 2,
`memvar- allowdot+ nostddefs+` 1. Files can switch options again with `#pragma options` (C970 does); that is the files'
own text and reaches all sides already.

### W0.3 Numbers

Plain run with the oracle against the new baseline: exit 0 (new 0, changed 0, fixed 0, unsupported +0/-0, A new 0, V new 0);
crashes 0 on the old side, the new side and in the oracle. Totals of the whole corpus: Unsupported 151, Allowlisted 74,520,
Mismatch 1,707; oracle 54 disagreements, all FoxPro.

The reclassified FoxPro files (132, all in scope now; 55 of them have U or M lines):

| Files | U | M unattributed | M cascade | M xsparser:* | V (ANTLR ok, new error) | Allowlisted |
|---:|---:|---:|---:|---:|---:|---:|
| 132 | 121 | 24 | 22 | 294 | 54 | 1,653 |

The quirk M: Q66 235, Q67 29, `Set(` 8, Q32 6, Q65 5, Q73 4, Q3/Q12 3, Q79 2, Q52 2, Q53 1. Before W0 the same files were
foreign (parsed as Core) with U 74, M 351 (unattributed 28, cascade 4), V 1, plus U 10 of the script folder (W0.6).

Gate view (`--gate` figures of the plain run, oracle on): in-scope U 121, M other than `xsparser:*` 46, V 54; foreign U 10
(the script folder) / M 0 / V 0; invalid U 20 / M 20 / V 0; **gate FAIL**. All 121 U, all 46 non-quirk M and all 54 V lie in
reclassified files; outside them in-scope U, non-quirk M and V are 0, as before W0. The `--gate` view stays red until Task 10
(ruling R4 of sub-project 1).

### W0.4 Baseline and hashes

- Step 1 (plain run on the old baseline, exit 1): baseline new 77, changed 0, fixed 87, unsupported +41/-19; A new 25,
  changed 12, fixed 60; V new 53.
- Step 2: one `--update-baseline --accept "**"` run (ruling R5). `git diff -U0 baseline.tsv` touches 67 paths, all in
  `RECLASSIFIED` (+77 M, -87 M, +41 U, -22 U, +37 A, -72 A, +53 V; no F line: the file texts did not change). `baseline.tsv`
  stays LF.
- Step 3: `adapter-output.tsv` re-recorded with `XS_WRITE_ADAPTER_HASHES=1`: 264 lines changed (editor and walker hash of all
  132 reclassified files), no other line, no CRASH; the rerun without the variable passes. `expected-unsupported.json` lists no
  corpus file and needed no change.

### W0.5 Construct list (the work list of Tasks 4-10)

Unsupported constructs of the FoxPro files (diffs / files):

| Construct | U | Files |
|---|---:|---|
| `DIMENSION` (`foxdimvardecl`) | 46 | 17: C765, C771, C946, C965, C985, R742, R782, R788, R789, R822, R829, R910, FileVersionTests, FoxArraytests, MiscTests, TypeTests, WrappedStubsTests |
| `unexpected 'ARRAY' in LocalDeclarationStatement` (`LOCAL ARRAY a(…)`) | 31 | 12: C837, R742, R782, R789, R822, R861, AMembersTests, ATagInfoTests, AUsedTests, FoxArraytests, IntrospectionTests, WrappedStubsTests |
| `entity: DEFINE CLASS` (`foxclass`) | 14 | 7: C771, C922, C928, C929, R709, R935, OOPTests |
| `unexpected 'M' in ForeachStatement` (`FOR EACH m.x IN`, `varidentifier`) | 8 | C833, R828 |
| `unexpected '(' in MemvarDeclarationStatement` (`PUBLIC/PRIVATE a(…)`, `foxdimvar`) | 8 | CopyToTests |
| `unexpected 'OR' in LocalDeclarationStatement` (FoxPro keywords as names: `LOCAL or, not`) | 5 | R682 |
| `LPARAMETERS` (`foxlparameters`) | 3 | C698, R926 |
| `unexpected '(' in LocalDeclarationStatement` (`LOCAL a(…)`) | 2 | R861 |
| `entity: modifiers + name (file-wide variable)` (FoxPro `PUBLIC` at file level, `filewidevar`) | 2 | R709 |
| `entity: ENDDEFINE` | 1 | R935 |
| `DECLARE` (`DECLARE … IN dll`, `foxdll`) | 1 | R742 |

Mismatch causes other than quirks (diffs / files):

| Cause | Area, field | M | Files |
|---|---|---:|---|
| cascade | Entities/Locals MissingInNew (methods of a skipped `DEFINE CLASS`) and ExtraInNew (its methods as file-level functions/procedures) | 17 | C771, C922, C928, R709, R935, OOPTests |
| cascade | Entities `blockTokens`/span of `ClearVariantsCompile` (runs over a skipped region) | 5 | CommandTests |
| unattributed | Locals ExtraInNew (`Start`, `CreatePublicArray`; cause not analysed yet) | 4 | R742, R789, R822, R868 |
| unattributed | Entities/Blocks lines 3 later in the new side (`span.startLine`, `token.line`, …; cause not analysed yet) | 9 | R920 |
| unattributed | Blocks `keyword` `For Each` vs `For` (6 fields) | 6 | AMembersTests |
| unattributed | Locals `isArray` old false, new true | 3 | SetDateCommandTests |
| unattributed | Entities ExtraInNew `Field ThisForm` | 1 | C976 |
| unattributed | Entities MissingInNew `Class xyz` | 1 | CommandTests |

V lines (ANTLR ok, new parser error), 54 files: C688, C688_2, C698, C765, C771, C833, C837, C896, C913, C922, C928, C929, C946,
C965, C970, C976, C985, R682, R683, R701, R709, R741, R742, R748, R749, R782, R788, R789, R822, R828, R829, R846, R851, R861,
R864, R868, R873, R910, R926, R927, R935, R936, AMembersTests, ATagInfoTests, AUsedTests, CopyToTests, FileVersionTests,
FoxArraytests, IntrospectionTests, MiscTests, OOPTests, TallyTests, TypeTests, WrappedStubsTests. First new-parser diagnostic:
`XS1003 'identifier' expected` 38, `XS9002` entity (`DEFINE CLASS` 5, file-level `PUBLIC` 3, `[Obsolete];` 1) 9, `XS1073`
6 (`pubarray [2,2]`, `as TestClass`, `Test(3)`, `INTEGER GetActiveWindow IN user32`, `AS LONG`, `(3,3)`), `XS1003 ')' expected`
1 (C970).

### W0.6 Rulings

- **Script folder** (`src/Runtime/XSharp.VFP.UI/FoxProClassMembers/**`, only `dumpMembers.PRG`): stays out (foreign-dialect).
  It is a Visual FoxPro tool script (top-level code that dumps the members of the VFP base classes into generated X# files),
  in no project and so with no project options; parsing it as FoxPro would need a dialect field in `scope.json` (and a
  scope-aware `DialectFor`) for this one file. The reason in `scope.json` says so. Its frozen lines are unchanged (U 10).
- **C970** (the one V line before W0): FoxPro parsing does not remove it. Cause: the `Type.:Member` form
  (`System.Int32.:MaxValue`, line 45; the first error at token 147, `XS1003 ')' expected` inside `xAssert( … )`). A probe
  `? System.Int32.:MaxValue` gives `XS1073 Unexpected token '.:MaxValue'` in the new parser and ok in ANTLR, in Core as in
  FoxPro: a gap of the new parser's Core grammar, not a FoxPro construct. It stays a V line of the FoxPro work list; its fix
  belongs to whoever owns the `.:` form (candidate for a new OI).

### W0.7 Crashes

None: old side 0, new side 0, oracle 0.

### W0.8 Fixture corpus and fixture gate

`src/Compiler/src/Compiler/XSharpSyntax.Tests/FoxFixtures/`: 19 fixtures, one per grammar form (names as XSharp.g4 rules), plus
`FoxFixtures.xsproj` (Dialect FoxPro, `MemVar` true; never built), `baseline.tsv`, `allowlist.json` (the generic `**` entries of the
main allowlist, so the Q10/Q18 span quirks do not show as U/M) and `scope.json` (empty). `FoxFixtureTests` checks the file list.
The ANTLR oracle accepts all 19. `--corpus-root` now passes `memvar+` of a FoxPro project to all sides (`ExternalCorpus.OptionsOf`
and the oracle call of `DiffRun`); other dialects of an external corpus are unchanged.

```
XSharp.Syntax.Diff.exe --corpus-root <FoxFixtures> --baseline <FoxFixtures>/baseline.tsv --allowlist <FoxFixtures>/allowlist.json --scope <FoxFixtures>/scope.json --gate --out <scratch>
```

Start point (red, as expected): in-scope U 54, M 38 (37 not `xsparser:*`: cascade 25, unattributed 12), V 17, allowlisted 22, crashes 0.
Per fixture (U/M/V): doStmt 0/0/0, text-endtext 0/0/0, filewidevar-public 0/0/1, for-each 6/12/1, foxaddobjectclause 5/0/1,
foxclass-ctor-dtor 4/7/1, foxclass 6/1/1, foxclassvars 6/1/1, foxdimvardecl 5/1/1, foxdll 1/0/1, foxexpressionStmt 0/0/1,
foxfield 8/0/1, foximplementsclause 1/0/1, foxlparameters 3/0/1, foxmemvardecl 0/0/1, foxmethod 7/16/1, foxpemcomattrib 2/0/1,
foxtextoutStmt 0/0/1, m-dot-name 0/0/1.

## W2. The rest of the construct list, quirk catalogue, gate run, Gate 0

### W2.1 Numbers

| Step | Commit | In-scope U | In-scope M other than `xsparser:*` | In-scope V | Fixture gate (U/M/V) |
|---|---|---:|---:|---:|---|
| W0 start (Task 2) | `4472035b23` | 121 | 46 | 54 | 54 / 37 / 17 |
| Task 9 end | `0f67c2981f` | 5 | 19 (unattributed 14, cascade 5) | 6 | 0 / 0 / 0 |
| **W2 end (Task 10)** | `7ad70029d4` | **0** | **0** | **0** | 0 / 0 / 0 |

Gate run (`--gate`, oracle on, final baseline, head `7ad70029d4`): **exit 0, gate PASS**. Whole corpus: Crash 0, Unsupported 30,
Allowlisted 74,697, Mismatch 1,737; baseline new 0, changed 0, fixed 0, unsupported +0/-0; A lines new 0, changed 0; Oracle C1 0
disagreements, V lines new 0. Gate view: in-scope U 0, M other than `xsparser:*` 0, V 0; foreign U 10 / M 0 / V 0 (the FoxPro
script folder, W0.6); invalid U 20 / M 20 / V 0; stale invalid-code files 0, unused scope entries 0. The plain run (no `--gate`)
exits 0 as well. Fixture gate (`FoxFixtures`, `--gate`): exit 0, PASS (U 0, M 0 other than `xsparser:*`, V 0); its plain run exits 0.
Suite: 11,437 tests, all pass (11,425 + 12 new).

The 132 FoxPro files after W2: Mismatch 371, all `xsparser:*`: Q66 235, Q67 29, Q109 19, Q102 18, Q73 10, Q113 9, `Set(` 8, Q110 7,
Q32 6, Q103 6, Q65 5, Q52 4, Q3/Q12 3, Q114 3, Q79 2, Q111 2, Q100 2, Q53 1, Q112 1, Q106 1; Allowlisted 1,830; U 0; V 0.

### W2.2 The rest of the construct list

The W0.5 list minus what Tasks 4-9 built (FoxPro classes, members, ADD OBJECT, fields, entities, locals, `= expr`, `\` / `\\`, DO,
DECLARE ... IN, FOR EACH) left, at the Task 9 head: the `unexpected 'OR' in LocalDeclarationStatement` row (R682) and the V lines of
C970, C976, R682, R851, R861 and R936. The `FOR EACH m.x` row (C833, R828) and the other W0.5 rows were already 0 (Tasks 4-9).

| Construct | Files | What Task 10 did |
|---|---|---|
| FoxPro keywords as names (XSharp.g4 `keywordsoft`): THISFORM, AND, OR, NOT | R682 (`Function Not`, `LOCAL and, or, not`, `and := a and b`, `RETURN and and or and not not`), R851, R861, C976 (`thisform.Button.Caption = ...`, `PROTECT ThisForm AS Form`) | THISFORM, THIS_ACCESS, HELPSTRING, OLEPUBLIC, EXCLUDE, NOINIT, AND, OR, XOR and THEN are soft keywords of the new parser (the lexer makes them keywords in FoxPro only, so no other dialect changes); AND / OR / XOR stay binary operators behind an operand. NOT (a keyword of every dialect) is a name in FoxPro only, where an identifier is expected (`EatIdentifier`) or where no operand follows it (`IsFoxNotNameAt`); the other dialects keep the operator (OI-175). `(a) and (b)` is a cast of the call `and(b)`, as ANTLR reads it (probe of the ANTLR tree). EACH stays no soft keyword (the lexer keeps it a keyword behind FOR only). |
| `Type.:Member` (OI-169, Ruling F-R3) | C970 (`System.Int32.:MaxValue`), R936 (`Foo.:Bar`) | XSharp.g4 #accessMember / #accessMemberLate with DOTCOLON, every dialect: a DotMemberAccessExpression with the `.:` operator token, never a type or qualified name. No Core/VO corpus file has the form. |

Tests (RED first): `ParserMemberAccessTests.DotColonMember_Forms`, `ParserFoxStatementTests.FoxWordOperators_AsNames` and
`FoxThisForm_AsName`, each with the oracle; `WordOperators_OtherDialects_Unchanged` pins Core and VO.

### W2.3 Quirk catalogue (XsParser behaviour, not reproduced; FoxPro files only)

The FoxPro quirks of the sub-project, with their gate counts (FoxPro files, head `7ad70029d4`). Q102-Q111 come from Tasks 7-9; Task 10
adds Q112-Q114 and the FoxPro form of Q73. All rules sit in `CauseAttributor.FoxQuirk` (first in `CauseOf`, FoxPro files only, in
front of the cascade rule); each has attributor tests with negatives. Lines: main corpus; the fixture gate's count in brackets where
the main corpus has none.

| Q | Lines | XsParser behaviour | Cause rule |
|---|---:|---|---|
| Q102 | 18 | ParseFoxMethod checks FUNCTION/PROCEDURE with ParseFuncProcType (La1 only, XsParser.prg:3534, :2663), so every FoxPro method is a nameless Method | the nameless Method pair and its locals |
| Q103 | 6 | ParseFoxClass reads the AS type (:3502) and never stores it | baseTypeName null / set of a FoxPro class |
| Q104 | 0 (4) | an initialised field line loses its AS type (:3650-3666) | typeName/sourceCode of such a field |
| Q105 | 0 (1) | ADD OBJECT takes the modifiers in front of ADD (:3700) | modifiers Public of an ADD OBJECT member |
| Q106 | 1 | no entity for a DIMENSION line of a class (:3625) | the new ARRAY field and the run-over end |
| Q107 | 0 (1) | a dotted or element field line is a Field (Ruling R10) | the old Field of such a line |
| Q108 | 0 (3) | a typed or FIELD line in a method body stays in the method (Ruling R10) | the class member, its local, the run-over end |
| Q109 | 19 | the FoxPro declaration lines XsParser stops reading (LPARAMETERS, PARAMETERS, MEMVAR, PRIVATE, PUBLIC, LOCAL, DIMENSION, DECLARE) | the locals behind the stop point and their values |
| Q110 | 7 | no entity for `DECLARE ... IN dll` (Ruling R10) | the new VODLL, the (Global Scope) of a DLL-only file, the run-over end, since Task 10 bounded by the next old entity behind the DLL line |
| Q111 | 2 | a match word of the file's own #translate as UDC_KEYWORD | since Task 10: FoxPro files only, a rule line in front of the block |
| **Q112** | 1 | IsId (:1397) takes the FoxPro soft keywords of IsKeywordFox (:4263), which lacks THISFORM: a member or local named ThisForm is not built (C976 `PROTECT ThisForm AS Form`) | an Entities / Locals ExtraInNew named ThisForm with no old element at its start |
| **Q73** (FoxPro form) | 6 of 10 | the entity loop skips the UDC_KEYWORD tokens at the start of a line (ParseUdcTokens :190, :682) and IsStartOfEntity sees the entity keyword behind them: `CLEAR CLASS xyz` (FoxProCmd.xh) is a Class in a method body and ends the method (CommandTests); the mechanism of Q73's COPY STRUCTURE | the old entity on a line `<command word of the FoxPro standard header> <its keyword> name` (MissingInNew) and the span end / blockTokens diffs of the old entity in front of it; the 4 C913 COPY STRUCTURE lines keep Q73 |
| **Q113** | 9 | a string literal continued with ';' over lines (`"abc ;` / `def"`, R920): the old line numbers behind it are too low by the continued line breaks (the offsets are right) | a line field diff (span lines, blockTokens / block token lines, parameter lines) whose New − Old is the count of such breaks in front of the new line, not 0 |
| **Q114** | 3 | the `id AS type` branch of ParseForLocalDeclaration (:2936-2942) never sets IsArray (the LOCAL branch :3237-3239 does for a type ending in ']'): `FOREACH oPair AS STRING[] IN` (SetDateCommandTests) | a Locals isArray false → true of a local on a `FOREACH name AS ...] IN` line |

No allowlist entries were added: none of the four new shapes has an existing `when` fact (ruling R13); they keep cause rules only.
No old-side crash, so no `scope.json` entry. Next free quirk number: **Q115**.

R14 (cause histogram outside the FoxPro files): the histogram of category × cause × allowlist entry of every diff outside the 132
FoxPro paths is identical before Task 10 (`0f67c2981f`, 166 classes, 72,867 A, 30 U, M under 58 causes, cascade included) and at `7ad70029d4`.

### W2.4 Baselines and hashes

- `baseline.tsv` (FoxPro paths only, ruling F-R5): two `--update-baseline` runs, `--accept` C976.prg and then R861.prg. `git diff
  -U0`: 27 lines, -6 V (C970, C976, R682, R851, R861, R936; the oracle now agrees), -1 U (R682), -8/+8 A (C976) and -2/+2 A (R861; the
  constructors and methods behind the `thisform` lines end earlier on the new side now, the same allowlist entries). Every changed line
  lies in a RECLASSIFIED path; no other line changed.
- `IdeFixtures/adapter-output.tsv`: 12 lines, editor and walker hash of C970, C976, R682, R851, R861 and R936; no other line.

### W2.5 Task 9 review carry-ins

1. Q111: limited to FoxPro files and to a rule line in front of the diff (negatives for Core and a block in front of the rule).
2. Q110: the span end form is bounded by the next old entity behind the DLL line; negatives for an old end in front of the DLL line and
   one that runs over the next old entity.
3. `\` / `\\` guards: kept as they are and commented (`XsLanguageParser.Statements.cs`): BACKSLASH occurs anywhere, only one at the start
   of a FoxPro line gets a TEXT_STRING_CONST; BACKBACKSLASH exists only there.
4. `DECLARE ... IN` in a FoxPro method: invalid code for ANTLR too; both modes end method and class at the line; pinned by
   `FoxDll_InsideFoxMethod_EndsTheClass`, OI-174.
5. A `\` line in VO and Core keeps its reading (Ide: UdcStatement with XS9002, Compiler: an expression statement with XS1003):
   `BackslashLine_OtherDialects_KeepsOldReading`.
6. Ruling F-R13: the pieces of a VO / Core `DO name WITH x` line are the old lexer's, no UDC keyword (the old UdcStatement marked only a
   first token that a standard-header command word accounts for; DO is none): `IdeTokenViewTests.DoWithLine_PiecesAsBefore`.

### W2.6 Rulings applied

- R10: the adapter keeps the ThisForm member and the array FOREACH local; Q112 and Q114 catalogue XsParser's behaviour.
- R13: no allowlist entry without a cheap `when` fact. R14: met (W2.3). F-R3: OI-169 fixed here. F-R4: no M or V line of the gate
  run comes from the corpus defines that are not passed. F-R5: baselines re-recorded per path. F-R13: checked (carry-in 6).
- XsParser.prg is unchanged.

### W2.7 Gate 0 (Core/VO)

Release build of `src/XSharpSyntax.slnx` at `7ad70029d4`, `XSharp.Syntax.Bench.exe --all --net48 --seed 4711 --affinity FFFF`, one run
(22:16-22:52) with nothing else running; the bench's AffinityGuard held the bench and every child on 0xFFFF with EcoQoS opted out
(`processCheck` ok, 11 repins, 0 re-opt-outs). `BenchCorpus` is unchanged (Core/VO only). The number is not bimodal against the last
two values, so no second run was made. Evidence: the session scratchpad `bench\t10-bench-results.json` (not committed).

| Measurement (net48, 2,000 edits) | Dialects 1 W2 run 1 | Dialects 1 W2 run 2 | **Dialects 2 W2** |
|---|---:|---:|---:|
| **incremental p95 with diagnostics, aggregate (Gate 0 field)** | 2.776 | 3.103 | **2.648** |
| p50 with diagnostics | 0.234 | 0.263 | 0.228 |
| `WithChangedText` p95 | 2.371 | 2.834 | 2.246 |
| diagnostics only p95 | 0.133 | 0.148 | 0.130 |
| edits with a GC | 104 | 104 | 104 |
| p95 with diagnostics, edits without a GC | 0.864 | 0.974 | 0.897 |
| per document p95 with diagnostics: concat-core / concat-vo | 2.273 / 3.430 | 2.398 / 4.196 | 2.085 / 3.802 |
| new-parser retained bytes (memory detail) | 344,495,448 | 344,507,736 | 344,932,408 |
| reparse outcomes | IncrementalMember 1,654, IncrementalMemberRange 227, Incremental 78, IncrementalRange 22, PreprocessorTrivia 18, NoContainingEntity 1 | the same | the same |

Gate 0 holds (< 10 ms) and the field lies inside the spread of the last two runs; the reparse decisions are the same edit for edit,
the GC count is unchanged and the retained trees are 0.1 % larger (not analysed further). The new-parser
full parse on .NET Framework: median 3,211.6 ms over 10 runs, no failures.

### W2.8 Final review fix wave

Source: final whole-branch review `e02abc8c33..e9a189ba97` (With fixes: 2 Important, minors), rulings F-R16 and F-R17.

- **SCAN ... ENDSCAN (Important 1, F-R16).** XsParser builds a closed Scan block for FoxPro `SCAN ... ENDSCAN` / `END SCAN` (its
  formatting rules SCAN,ENDSCAN and SCAN,END SCAN; every token UDC_KEYWORD; ENDSCAN one `EndScan` child, END SCAN two `End Scan`
  children; no jump target). The new side built none, and R697's `M Blocks MissingInNew block|381` was attributed to Q66, whose
  mechanism (a block that never closes) does not apply. `BlockBuilder` builds the Scan block now (FoxPro only; an open SCAN ends with
  its statement list, so never outlives a member). Q66 no longer takes a closed old Scan block in a FoxPro file; the literal "no closed
  command block" narrowing was tried first and turned R915's 7 Q66 lines (a closed `locate for` FOR block that took the NEXT of the FOR
  around it, Q66's second shape) unattributed, so the narrowing is limited to the Scan keyword. A scratch probe (SCAN FOR / nested SCAN /
  ENDSCAN / END SCAN inside a FOR, a SCAN without end) gives no diff against the old side. Baseline: the R697 line is gone (per path,
  F-R5); `adapter-output.tsv`: R697's editor hash.
- **Oracle start rule (Important 2, F-R17, F-R18).** `XsOracle` parses FoxPro with `foxsource` (the compiler's start rule). One
  verdict flips: C687 (`PRIVATE i1` in front of the first FUNCTION) is ANTLR ok, new parser error (`XS9002 ... entity 'PRIVATE i1'`);
  no other main corpus or fixture verdict changes. Ruling F-R18: C687 is the first entry of `oracle-allowlist.json`, narrowed to that
  fact by the new optional field `newFirstDiagnostic` (exact text of the new parser's first diagnostic), reason OI-176; remove it when
  OI-176 (the leading statement block) is done. Gate: Oracle C1 1 disagreement, 1 allowlisted, V 0.
- **Minors.** THEN / AND cast shapes pinned with the oracle (ANTLR SLL and LL build the same casts; upstream OI-177, noted in OI-175);
  the Task 10 soft keywords as names (oracle-checked); the skim-check test asserts equal 1 and skipped bodies; OI-178 (header-word cache
  keyed by dialect only), OI-179 (`XsIdeDocument.Update` and a lone CR, with OI-126), FoxPro keystroke note in OI-168; doc nits.

Numbers (main gate, head before the fix wave → after): Mismatch 1,737 → 1,736, Allowlisted 74,697, Unsupported 30; in-scope U 0, M
other than `xsparser:*` 0, V 0; gate PASS before and after; plain runs exit 0. FoxPro files: Q66 235 → 234, every other cause count
unchanged. Fixture gate unchanged (U 0, M 69 all `xsparser:*`, V 0, PASS). R14: the histogram outside the FoxPro files (166 classes)
is identical before and after. Suite 11,440 → 11,446.

## W3. VS enablement and manual check

### W3.1 What changed
- `XsIdeDocument.Supports` is true for `Core`, `VO`, `XPP`, `Harbour` and `FoxPro` (ignoring case); `Vulcan` and `XBaseNet`
  stay on `XsParser`. Test `Supports_AllCorpusDialects`; the doc comments of `Supports` and `IdeParseOptions.Dialect` say so.
- `SkimCheck.CanonicalDialect` and the usage text know `FoxPro`. The skim check's body count did not count the methods of a
  FoxPro class (`FoxMethodSyntax`), so any `DEFINE CLASS` file showed `bodyCount`; fixed (a gap of the check, not of the
  parser), test `SkimCheck_FoxProClassMethods_Equal`. The "unknown dialect" case of `SkimCheck_BadArguments_ExitCode2` uses `Vulcan`.
- `SourceWalker.UsesNewParser` needed no change (it asks `Supports`). `adapter-output.tsv` and `baseline.tsv` unchanged.

### W3.2 Build results
- Suite (Debug): 11,440 pass (red first: 3 failures, `Supports_AllCorpusDialects` and the two `foxpro` canonical-name cases).
- `src/Compiler.slnx` Debug: the only error is `taskkill ... XSCompiler.exe` exit 128 (no such process) in the `XSCompiler`
  project; `ProjectPackage2022` Release `-p:Platform=AnyCPU`: 0 errors, no deploy; `source.extension.vsixmanifest` not modified.
- The Debug build (deploy into `17.0_1333e1baExp`) is the controller's, after the user's go.

### W3.3 Manual check (user, VS 2022 Exp, solution `FoxCheck.sln`; the folder is in the session scratchpad, not in the repo)
Solution: `FoxApp` (Dialect FoxPro, `memvar+`, `allowdot+`) and `CoreApp` (Core); mapped to `Debug|Any CPU`. Open first:
`FoxApp\Main.prg`. It holds `DEFINE CLASS Account AS Custom OLEPUBLIC` (`PROTECTED nSecret`, `HIDDEN cPin`, initialised fields,
`nBalance = 0 AS Int`, `DIMENSION aHistory[10]`, `aLimits[3] = 0`, `oChild.Name = "child"`, `ADD OBJECT oTimer`, `ADD OBJECT
PROTECTED oHelper`, `IMPLEMENTS`, `FUNCTION ... ENDFUNC`, `PROCEDURE ... ENDPROC`, `Total_ACCESS` / `Total_ASSIGN`, `IF (x) THEN`
and `IF (a) AND (b)` in `Init`), `DEFINE CLASS Savings AS Account`, `FUNCTION Start` with `DO Report WITH ...`, the file-level
`DECLARE INTEGER GetTickCount IN kernel32`, the file-level `PROCEDURE Report` (`LPARAMETERS`, `LOCAL`, `PRIVATE`, `PUBLIC`,
`DIMENSION aRows[5, 2]`, `FOR ... ENDFOR` with a `SCAN FOR ... ENDSCAN` inside, `SCAN ... END SCAN`, `TEXT TO ... ENDTEXT`) and
`PROCEDURE Banner`. `FoxApp\MainProgram.prg` (final review F-R17) is a VFP main program: `LOCAL`, an assignment, `?` and `DO Helper WITH`
in front of the first entity, then `PROCEDURE Helper`.
Changed by the final review's fix wave (W2.8): the file had `#include "FoxProCmd.fh"`, a header that does not exist (the FoxPro standard
header `FoxProCmd.xh` comes in by itself unless `nostddefs+`), so the line is gone; the `DECLARE ... IN` line stood inside
`PROCEDURE Report`, where it is invalid code (a DLL declaration is an entity, XSharp.g4 foxdll; ANTLR and the new parser end the procedure
there, OI-174), so the rest of `Report` was a skipped region; it is a file-level line now. The check files are for the editor and were not
compiled. Both files parse without difference through the skim check (`--skim-check <folder> --dialect FoxPro`: equal 2, 11 skipped
bodies); the diff runner over the two files (old side against new, oracle on) gives no Blocks diff (the SCAN blocks match) and for
`MainProgram.prg` ANTLR ok / new parser error (the leading statement block, OI-176).

**Option on** (Tools > Options > X# > the new-parser option; restart; open `FoxCheck.sln`):
1. Log (`%TEMP%\XSharp.Intellisense\`): `XSharpClassifier.ParseAsync new parser v=N` for `FoxApp\Main.prg`, no `XsParser` fallback line.
2. Navigation bar: types `Account` and `Savings`, global scope with `Start`, `GetTickCount`, `Report`, `Banner`; members of `Account`:
   fields, `Deposit`, `Reset`, `Audit`, `Total` (property from `_ACCESS` / `_ASSIGN`), `Init`. Compare with the option off.
3. Outlining: `DEFINE CLASS ... ENDDEFINE`, `FUNCTION ... ENDFUNC`, `PROCEDURE ... ENDPROC`, `IF ... ENDIF`, `FOR ... ENDFOR`,
   `SCAN ... ENDSCAN` (inside the FOR) and `SCAN ... END SCAN` (F-R16: the Scan block as XsParser builds it), `TEXT ... ENDTEXT`, the
   file-level procedures. Keyword matching: `SCAN` with its `ENDSCAN` / `END SCAN`.
4. Colours: keywords (`DEFINE`, `CLASS`, `ENDDEFINE`, `ADD OBJECT`, `IMPLEMENTS`, `DO ... WITH`, `DECLARE ... IN`, `TEXT`, `SCAN`), comment
   lines (`*`), `THIS`. **`IF (x) THEN` and `IF (a) AND (b)`** (in `Account:Init`): both are casts for the compiler and the new parser
   (`(x) THEN` a cast of the name THEN, `(a) AND (b)` a cast of the call AND(b); pinned since the fix wave, upstream OI-177): check that
   `THEN` is not coloured as an error and that `IF` still outlines and matches `ENDIF`; the `AND` line must outline the same way.
4a. `FoxApp\MainProgram.prg` (main program): as with XsParser, no entity, local or block for the leading lines (`LOCAL nCount` ...
   `DO Helper WITH nCount`); `Helper` in the dropdown with its local `j` and its FOR outline; no hang or error. The new parser keeps the
   leading lines as a skipped region (OI-176).
5. Typing: in the class header (`AS Custom` to `AS Session`, rename), in a method (add lines), in a field line (change `nBalance = 0`),
   in a file-level procedure (add lines, new `PROCEDURE Foo`): dropdowns and outlining follow; log shows `incremental=True` where the edit
   is inside one member.
6. Delete `ENDDEFINE`: the class runs on to the next entity that cannot be a member, no hang or error; retype it: the tree is as at the start.
7. `CoreApp`: dropdowns, outlining, typing as before. Completion of locals in `Report` (`cLine`, `i`) and Goto Definition on `Account`.

**Expected differences from the old path (rulings F-R9, F-R10, R10; not failures):**
- `DIMENSION aHistory[10]` in the class gives an ARRAY field (XsParser's ParseFoxFields intends one, XsParser.prg:3625-3641, but its
  dump shows none; Ruling F-R9, Q106).
- Dotted and element lines (`oChild.Name = "child"`, `aLimits[3] = 0`) give no member.
- `ADD OBJECT PROTECTED oHelper` is Protected (XsParser: Public); `oTimer` Public.
- Kept as XsParser: no default Public on the class, the header SourceCode before `OLEPUBLIC`.
- More locals than the old path: names after the point where XsParser stops reading a declaration line; typed `LPARAMETERS` keep their type;
  `PRIVATE` / `PUBLIC` names are USUAL; an `&` name is a local only in `PRIVATE` / `PUBLIC`; `DIMENSION` of a member gives no local.
- Q110: `DECLARE INTEGER GetTickCount IN kernel32` is an entity named by the alias (a DLL function) with the new parser; XsParser gives none
  (Ruling R10).
- Q102 and friends match XsParser where it is wrong in a way the gate cannot tell apart: methods of a class are named (XsParser: nameless,
  `_ACCESS` / `_ASSIGN` never a property, Q102); the base type is stored (Q103); an `AS` type on an initialised field line is kept (Q104);
  `ThisForm` as a name works (Q112); `CLEAR CLASS xyz` style command lines are no class entity in a body (Q73); lines after a `;`-continued
  string have the right line numbers (Q113); `FOREACH x AS T[]` marks the array (Q114). See §W2.3 for Q102-Q114.

**Option off:** restart with the option unticked; no `new parser` lines in the log; dropdowns, outlining and colours as before this change;
`XSharp.Syntax.Ide` is not loaded.

### W3.4 Result
VS check passed (user, 2026-11-05, VS 2022 Exp, option on, `FoxCheck.sln`): navigation bar, outlining, colours, `MainProgram.prg` and typing as
listed in W3.3; the expected differences as listed. Option-off pass (user, 2026-11-05): works as before; the log has no `new parser`
line and FoxApp files run through XsParser (`ManualParse`).

One deploy finding on the way: the first deploy (08:29) carried a stale `XSharp.Syntax.Ide.dll` from 2026-11-04 (fresh hive timestamp, old
content without FoxPro in `Supports`), so FoxApp files ran through XsParser (log `ManualParse`; nameless `() As USUAL` methods, no
`GetTickCount`). The VSIX takes the DLL from `Artifacts\Shared\Debug` (`$(VsExternalDir)`), and neither the `Compiler.slnx` nor the
`XSharpSyntax.slnx` build had refreshed that copy. After an explicit Debug build of `XSharpSyntax.Ide.csproj` the redeploy (08:45) carried
the right DLL (checked with ilspycmd), and the check above ran on it. No code change came out of it.

## Appendix RECLASSIFIED

The 132 repo-relative paths that parse as FoxPro since W0:

```
src/CompilerTests/Applications/C686/Prg/C686.prg
src/CompilerTests/Applications/C687/Prg/C687.prg
src/CompilerTests/Applications/C688/Prg/C688.prg
src/CompilerTests/Applications/C688/Prg/C688_2.prg
src/CompilerTests/Applications/C697/Prg/C697.prg
src/CompilerTests/Applications/C698/Prg/C698.prg
src/CompilerTests/Applications/C726/Prg/C726.prg
src/CompilerTests/Applications/C728/Prg/C728.prg
src/CompilerTests/Applications/C729/Prg/C729.prg
src/CompilerTests/Applications/C746/Prg/C746.prg
src/CompilerTests/Applications/C748/Prg/C748.prg
src/CompilerTests/Applications/C765/Prg/C765.prg
src/CompilerTests/Applications/C766/Prg/C766.prg
src/CompilerTests/Applications/C770/Prg/C770.prg
src/CompilerTests/Applications/C771/Prg/C771.prg
src/CompilerTests/Applications/C792/Prg/C792.prg
src/CompilerTests/Applications/C793/Prg/C793.prg
src/CompilerTests/Applications/C795/Prg/C795.prg
src/CompilerTests/Applications/C808/Prg/C808.prg
src/CompilerTests/Applications/C813/Prg/C813.prg
src/CompilerTests/Applications/C832/Prg/C832.prg
src/CompilerTests/Applications/C833/Prg/C833.prg
src/CompilerTests/Applications/C837/Prg/C837.prg
src/CompilerTests/Applications/C839/Prg/C839.prg
src/CompilerTests/Applications/C840/Prg/C840.prg
src/CompilerTests/Applications/C840b/Prg/C840b.prg
src/CompilerTests/Applications/C850/Prg/C850.prg
src/CompilerTests/Applications/C894/Prg/C894.prg
src/CompilerTests/Applications/C896/Prg/C896.prg
src/CompilerTests/Applications/C909/Prg/C909.prg
src/CompilerTests/Applications/C913/Prg/C913.prg
src/CompilerTests/Applications/C914/Prg/C914.prg
src/CompilerTests/Applications/C919/Prg/C919.prg
src/CompilerTests/Applications/C922/Prg/C922.prg
src/CompilerTests/Applications/C928/Prg/C928.prg
src/CompilerTests/Applications/C929/Prg/C929.prg
src/CompilerTests/Applications/C946/Prg/C946.prg
src/CompilerTests/Applications/C965/Prg/C965.prg
src/CompilerTests/Applications/C969/Prg/C969.prg
src/CompilerTests/Applications/C970/Prg/C970.prg
src/CompilerTests/Applications/C971/Prg/C971.prg
src/CompilerTests/Applications/C973/Prg/C973.prg
src/CompilerTests/Applications/C974/Prg/C974.prg
src/CompilerTests/Applications/C976/Prg/C976.prg
src/CompilerTests/Applications/C977/Prg/C977.prg
src/CompilerTests/Applications/C978/Prg/C978.prg
src/CompilerTests/Applications/C979/Prg/C979.prg
src/CompilerTests/Applications/C980/Prg/C980.prg
src/CompilerTests/Applications/C981/Prg/C981.prg
src/CompilerTests/Applications/C984/Prg/C984.prg
src/CompilerTests/Applications/C985/Prg/C985.prg
src/CompilerTests/Applications/C987/Prg/C987.prg
src/CompilerTests/Applications/C988/Prg/C988.prg
src/CompilerTests/Applications/C991/Prg/C991.prg
src/CompilerTests/Applications/R682/Prg/R682.prg
src/CompilerTests/Applications/R683/Prg/R683.prg
src/CompilerTests/Applications/R697/Prg/R697.prg
src/CompilerTests/Applications/R701 FoxPro MemberAccess/Prg/R701.prg
src/CompilerTests/Applications/R707/Prg/R707.prg
src/CompilerTests/Applications/R708/Prg/R708.prg
src/CompilerTests/Applications/R709/Prg/R709.prg
src/CompilerTests/Applications/R741/Prg/R741.prg
src/CompilerTests/Applications/R742/Prg/R742.prg
src/CompilerTests/Applications/R748/Prg/R748.prg
src/CompilerTests/Applications/R749/Prg/R749.prg
src/CompilerTests/Applications/R751/Prg/R751.prg
src/CompilerTests/Applications/R758/Prg/Start.prg
src/CompilerTests/Applications/R782/Prg/R782.prg
src/CompilerTests/Applications/R785/Prg/R785.prg
src/CompilerTests/Applications/R786/Prg/R786.prg
src/CompilerTests/Applications/R787/Prg/R787.prg
src/CompilerTests/Applications/R788/Prg/R788.prg
src/CompilerTests/Applications/R789/Prg/R789.prg
src/CompilerTests/Applications/R790/Prg/R790.prg
src/CompilerTests/Applications/R803/Prg/R803.prg
src/CompilerTests/Applications/R822/Prg/R822.prg
src/CompilerTests/Applications/R823/Prg/R823.prg
src/CompilerTests/Applications/R828/Prg/R828.prg
src/CompilerTests/Applications/R829/Prg/R829.prg
src/CompilerTests/Applications/R831/Prg/R831.prg
src/CompilerTests/Applications/R842/Prg/R842.prg
src/CompilerTests/Applications/R843/Prg/R843.prg
src/CompilerTests/Applications/R846/Prg/R846.prg
src/CompilerTests/Applications/R851/Prg/R851.prg
src/CompilerTests/Applications/R855/Prg/R855.prg
src/CompilerTests/Applications/R861/Prg/R861.prg
src/CompilerTests/Applications/R864/Prg/R864.prg
src/CompilerTests/Applications/R868/Prg/R868.prg
src/CompilerTests/Applications/R873/Prg/R873.prg
src/CompilerTests/Applications/R910/Prg/R910.prg
src/CompilerTests/Applications/R915/Prg/R915.prg
src/CompilerTests/Applications/R920/Prg/R920.prg
src/CompilerTests/Applications/R926/Prg/R926.prg
src/CompilerTests/Applications/R927/Prg/R927.prg
src/CompilerTests/Applications/R935/Prg/R935.prg
src/CompilerTests/Applications/R936/Prg/R936.prg
src/Runtime/XSharp.VFP.Tests/AMembersTests.prg
src/Runtime/XSharp.VFP.Tests/ATagInfoTests.prg
src/Runtime/XSharp.VFP.Tests/AUsedTests.prg
src/Runtime/XSharp.VFP.Tests/CastTests.prg
src/Runtime/XSharp.VFP.Tests/CommandTests.prg
src/Runtime/XSharp.VFP.Tests/CompObjTests.prg
src/Runtime/XSharp.VFP.Tests/CopyToTests.prg
src/Runtime/XSharp.VFP.Tests/CursorToXmlTests.prg
src/Runtime/XSharp.VFP.Tests/DateTests.prg
src/Runtime/XSharp.VFP.Tests/DirectoryTests.prg
src/Runtime/XSharp.VFP.Tests/EmptyTests.prg
src/Runtime/XSharp.VFP.Tests/FileVersionTests.prg
src/Runtime/XSharp.VFP.Tests/FinancialTests.prg
src/Runtime/XSharp.VFP.Tests/FoxArraytests.prg
src/Runtime/XSharp.VFP.Tests/InClauseAliasTests.prg
src/Runtime/XSharp.VFP.Tests/IndexOnTrimTests.prg
src/Runtime/XSharp.VFP.Tests/IntrospectionTests.prg
src/Runtime/XSharp.VFP.Tests/KeyMatchLookupTests.prg
src/Runtime/XSharp.VFP.Tests/MiscTests.prg
src/Runtime/XSharp.VFP.Tests/NumericTests.prg
src/Runtime/XSharp.VFP.Tests/OOPTests.prg
src/Runtime/XSharp.VFP.Tests/OtherTests.prg
src/Runtime/XSharp.VFP.Tests/ReplaceScopeTests.prg
src/Runtime/XSharp.VFP.Tests/SQLStatementTests.prg
src/Runtime/XSharp.VFP.Tests/SetDateCommandTests.prg
src/Runtime/XSharp.VFP.Tests/StrConvTests.prg
src/Runtime/XSharp.VFP.Tests/StrToFileBinaryTests.prg
src/Runtime/XSharp.VFP.Tests/StringTests.prg
src/Runtime/XSharp.VFP.Tests/TallyTests.prg
src/Runtime/XSharp.VFP.Tests/TypeTests.prg
src/Runtime/XSharp.VFP.Tests/UdcCommandFixTests.prg
src/Runtime/XSharp.VFP.Tests/VfpStringFunctionsTests.prg
src/Runtime/XSharp.VFP.Tests/WaitCommandTests.prg
src/Runtime/XSharp.VFP.Tests/WrappedStubsTests.prg
src/Runtime/XSharp.VFP.Tests/XmlToCursorTests.prg
src/Runtime/XSharp.VFP.UI.Tests/MenuFunctionTests.prg
```

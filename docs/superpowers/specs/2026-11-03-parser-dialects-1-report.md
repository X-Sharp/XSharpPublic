# Dialects Sub-project 1 Report: XBase++ and Harbour in the New Parser

| | |
|---|---|
| **Status** | Wave report; sections W0 (plan Tasks 1 and 2), W1 (Tasks 3-7) and W2 (Task 8: quirk catalogue, gate run PASS, Gate 0), W3 (Task 9: VS enablement, manual VS check passed 2026-11-04) and the final review fixes. Done |
| **Date** | 2026-11-03 |
| **Spec** | `2026-11-03-parser-dialects-1-xpp-harbour-design.md` (§2 W0) |
| **Plan** | `docs/superpowers/plans/2026-11-03-parser-dialects-1-xpp-harbour.md` (commit `75ce444711`) |
| **Branch** | `feature/parser-phase1-diff`; W0 code `2617c734ed`, baseline `14e925872e` |
| **Corpus** | `core-vo`, 2,356 files: Core 1,720, VO 600, XPP 32, Harbour 4 |
| **Old side** | `Artifacts\Shared\Debug\XSharp.VSParser.dll` (2026-11-03 14:40:35), `XSharp.CodeModel.dll` (2026-11-03 08:28:22), per `dump-info.json`; not rebuilt |

## W0. Parse dialect per file, start point

### W0.1 What changed

- `CorpusFiles.DialectFor` returns `XPP` for a file whose project dialect is `XBasePP` (viproj) or `XPP` (xsproj), `Harbour`
  for `Harbour`; VO and Core as before; FoxPro, Vulcan, XBaseNet and files in no project stay Core.
- All three sides get that dialect: the new side through `IdeOptions`/`IdeParseOptions.Dialect` (`XsIdeAdapter.ParseOptionsFor`
  now accepts Core, VO, XPP, Harbour and still throws for FoxPro), the old side through the dialect column of the corpus list
  (`XParseOptions.FromVsValues("dialect:XPP")`; the command-line parser accepts `xpp` and `harbour`), the oracle through
  `ParseOptionsFor`. The standard-header word cache (`IsStandardHeaderTranslateWord`) and the preprocessor scan of the old
  facts (`OldFacts.ScanPreprocessedLines`) are keyed by the real dialect as well.
- `CorpusScope`: only FoxPro is a foreign project dialect; `tester.prg` stays an invalid-code entry.
- Not changed: `XsIdeDocument.Supports` (Core, VO), `BenchCorpus.DialectFor` (Gate 0 stays comparable).
- Old side check: `C667.prg` dumped with `dialect:XPP` gives `{"kind":"Class","name":"Developer","classType":"XPP"}`, with
  `dialect:Core` the same class is `"classType":"Core"` with the `CLASS VAR` lines as nested classes named `VAR`.

### W0.2 Numbers

Plain run with the oracle against the new baseline: exit 0 (new 0, changed 0, fixed 0, unsupported +0/-0, V new 0); crashes 0
on both sides. Totals of the whole corpus: Unsupported 322, Allowlisted 74,343, Mismatch 1,676; oracle 18 disagreements.

The reclassified files (XPP and Harbour, all in scope now):

| Dialect | Files | Files with U or M | U | M unattributed | M cascade | M xsparser:* | V (ANTLR ok, new error) | Allowlisted |
|---|---:|---:|---:|---:|---:|---:|---:|---:|
| XPP | 32 | 25 | 215 | 61 | 24 | 4 (Q3/Q12 2, Q47 2) | 17 | 263 |
| Harbour | 4 | 1 | 3 | 0 | 0 | 0 | 0 | 14 |

The Harbour U is `C910.prg` (`unexpected '' in file`, 3 diffs, the end-of-file marker): the same line as under Core before W0.

Gate view (`--gate`, oracle on): in-scope U 218, M other than `xsparser:*` 85, V 17; foreign (FoxPro) U 84 / M 351 / V 1;
invalid U 20 / M 20 / V 0; **gate FAIL**. All 218 U, all 85 non-quirk M and all 17 V lie in reclassified files: outside them
the in-scope U, non-quirk M and V are 0, as before W0. So the gate verdict is the XPP start point, not a Core/VO regression; it
can pass again only when W1/W2 have worked the list below down (or the plan rules otherwise).

### W0.3 Baseline and hashes

- Step 1 (gate run on the old baseline, exit 1): baseline new 72, changed 3, fixed 26, unsupported +31/-13, A fixed 2, V new 17.
  All 24 files with a changed line are in `RECLASSIFIED`; the other 12 reclassified files give the same lines under their new
  dialect.
- Step 2: `--accept` takes one glob, so the update ran once with `--accept "**"` after step 1 had shown that only reclassified
  files differ. `git diff -U0 baseline.tsv` touches 24 paths, all in `RECLASSIFIED` (+75 M, -29 M, +35 U, -17 U, +17 V, -2 A;
  no F line: the file texts did not change). `baseline.tsv` stays LF.
- Step 3: `adapter-output.tsv` re-recorded with `XS_WRITE_ADAPTER_HASHES=1`: 72 lines changed (editor and walker hash of all 36
  reclassified files), no other line, no CRASH. `expected-unsupported.json` needed no change.

### W0.4 Construct list (the work list of W1/W2)

Unsupported constructs (diffs / files):

| Dialect | Construct | U | Files |
|---|---|---:|---|
| XPP | `entity: EXPORTED` (visibility section line) | 102 | 14: C960, C962, C963, R835, R885, R888, R889, R895, R896, R905, R905b, R906, R912, R924 |
| XPP | `unexpected 'FROM' in ClassDeclaration` (`CLASS x FROM y`) | 35 | 7: C963, R888, R888b, R889, R896, R906, R912 |
| XPP | `entity: unexpected token COLON` (`METHOD Class:Name` implementation) | 25 | 2: C667, R889 |
| XPP | `unexpected ':' in MethodDeclaration` | 20 | 2: R885, R889 |
| XPP | `unexpected '<name>' in ClassDeclaration` (`CLASS VAR`, `CLASS METHOD`, names after `VAR`/`METHOD` in the class body: CLASSVAR, CLASSFIELD, EXPORTEDFIELD, ANOTHERVAR, FOO, INITCLASS, LENGTH, METHODCALL, RANDOM, SOMEVAR) | 19 | C667, C963, R885, R889 |
| XPP | `entity: INLINE` / `INLINE` (`INLINE METHOD`) | 5 | R825, R889 |
| XPP | `unexpected '<name>' in AccessDeclaration` (`ACCESS [ASSIGN] METHOD`: CDOW, DAYS, DOW, METHOD) | 4 | R825 |
| XPP | `FINAL` (`FINAL CLASS`) | 2 | R825, R889 |
| XPP | `unexpected 'A' in FieldDeclaration` | 2 | R896 |
| XPP | `unexpected ',' in MethodDeclaration` | 1 | R889 |
| Harbour | `unexpected '' in file` (pre-existing, end-of-file marker) | 3 | C910 |

Mismatch causes of the XPP files (diffs / files):

| Cause | Area, field | M | Files |
|---|---|---:|---|
| unattributed | Entities `modifiers`: old `""`, new `Public` (methods of Core-style classes in XPP files: the old side writes no modifier for them; cause not yet analysed) | 33 | C904 and the five XSharp.XPP.Tests files |
| unattributed | Entities `classType` old `XPP`, new `Core`, with `blockTokens[0].start`/`.type` (2 each) | 6 | R888b, R912 |
| unattributed | Entities MissingInNew | 3 | C667, R889 |
| unattributed | Blocks MissingInNew 6, `children[2].token.type` 1 | 7 | C667, C968, R825 |
| unattributed | Locals MissingInNew 3, ExtraInNew 1, `typeName` 3, `span.*` 4, `expression` 1 | 12 | C667, R825, R835, R895 |
| cascade | Entities/Locals after an unsupported class line | 24 | C667, R825, R885, R889 |
| xsparser:Q3/Q12, Q47 | known quirks | 4 | C968, R897 |

V lines (ANTLR ok, new parser error): 17 XPP files, C667, C960, C962, C963, R825, R835, R885, R888, R888b, R889, R895, R896,
R905, R905b, R906, R912, R924.

### W0.5 Old-side entity shapes (Task 7's targets)

From the old dump of the W0 run (`XsParserBaseline`, `dialect:XPP`), fields `kind`, `name`, `parentPath`, `modifiers`,
`typeName`, `singleLine`, span `startLine:startColumn-endLine:endColumn` (0-based), start of `sourceCode`:

- **Declared and implemented method** (`C667.prg`: `SYNC METHOD LivesIn` in the class body, `METHOD LivesIn(cCountry AS STRING) AS LOGIC` after `ENDCLASS`), two members:
  - `{"kind":"Method","name":"LivesIn_declaration","parentPath":"Developer","modifiers":["Protected"],"typeName":"USUAL","singleLine":true,"span":"45:1-48:10","src":"PROTECTED : \r\n METHOD LivesIn_declaration"}`
  - `{"kind":"Method","name":"LivesIn","parentPath":"Developer","modifiers":["Protected"],"typeName":"LOGIC","params":["cCountry"],"singleLine":false,"span":"50:0-51:46","src":"METHOD LivesIn(cCountry AS STRING) AS LOGIC"}`
  - The declaration span runs to `ENDCLASS` (48:10): the `ACCESS CLASS METHOD Length` and `ACCESS METHOD Age` lines between
    give no entity. The implementation `METHOD Age() AS INT` is `{"kind":"Method","name":"Age","parentPath":"Developer","modifiers":[],"typeName":"INT","span":"53:0-59:20"}` without a declaration entity, and `CLASS METHOD Length AS DWORD` (line 58) gives none.
  - The `EXPORTED:` members of the class carry `["Protected"]`: the old side keeps the visibility of the earlier
    `PROTECTED:` section (fields FirstName, LastName, Country and every method of the class).
- **INLINE method**, one member: `C667.prg` `{"kind":"Method","name":"SayHello","parentPath":"Developer","modifiers":["Protected"],"typeName":"STRING","params":[],"singleLine":false,"span":"19:1-24:9","src":"INLINE METHOD SayHello() AS STRING"}`.
  In `R825.prg` `{"kind":"Method","name":"init","parentPath":"Days","modifiers":["Public"],"typeName":"USUAL","singleLine":false,"span":"14:4-24:17","src":"inline METHOD init"}`
  spans to `endclass` (24): the following `ACCESS METHOD Dow`, `ACCESS METHOD CDow` and `INLINE ACCESS ASSIGN METHOD Date(...)`
  give no entity, nor do the implementations `ACCESS METHOD Days:Dow` and `ACCESS ASSIGN METHOD Days:CDow` after it.
- **`ACCESS ASSIGN METHOD … VAR`**: no corpus file contains the form (searched `src/**/*.prg`). A scratch probe (not corpus)
  through the same old side, `dialect:XPP`:

  ```
  CLASS Probe
  EXPORTED:
      VAR _name
      ACCESS ASSIGN METHOD Name VAR _name
      METHOD Foo
  ENDCLASS
  METHOD Foo() AS INT
  ```

  gives `{"kind":"Field","name":"_name","parentPath":"Probe","modifiers":["Public"],"typeName":"USUAL","singleLine":true,"span":"2:4-3:41","src":"PUBLIC : \r\n VAR _name"}`:
  the property line gives no entity, and the field before it extends over it. `METHOD Foo` gives `Foo_declaration` (span
  `4:4-5:10`) and `Foo` (`7:0-9:0`), as for C667.

### W0.6 Crashes

None: old side 0, new side 0, oracle 0 crashes on the reclassified files.

## W1 progress

| Step | Commit | XPP U | XPP M (non-quirk: unattributed + cascade) | XPP V | Harbour U/M/V | Outside reclassified |
|---|---|---:|---:|---:|---:|---|
| W0 start | `14e925872e` | 215 | 89 (85: 61 + 24) | 17 | 3/0/0 | U/M/V 0, unchanged |
| Task 3 (XPP class, visibility sections, VAR lines) | `6b159554a5` | 93 | 109 (105: 62 + 43) | 16 | 3/0/0 | U/M/V 0, unchanged |
| Task 4 (XPP method/property declarations, inline methods) | `3871ecfbe3` | 17 | 182 (178: 83 + 95) | 4 | 3/0/0 | U/M/V 0, unchanged |
| Task 5 (file-level XPP method implementations) | `d3b5602635` | 0 | 186 (182: 83 + 99) | 0 | 3/0/0 | U/M/V 0, unchanged |
| Task 6 (missing ENDCLASS, incremental type ends) | `df8ba45678` | 0 | 186 (182: 83 + 99) | 0 | 3/0/0 | U/M/V 0, unchanged |
| Task 7 (adapter entities of XPP classes) | `6062145780` | 0 | 142 (129: 126 + 3) | 0 | 3/0/0 | U/M/V 0, unchanged |

Task 3: the baseline diff touches 17 paths, all in `RECLASSIFIED` (+30 M, -10 M, +19 U, -40 U, -1 V: R888b now passes the
oracle); `adapter-output.tsv` 34 lines (editor and walker hash of the same 17 files). Gate view: in-scope U 96, M other than
`xsparser:*` 105, V 16, gate FAIL as at W0. The `EXPORTED:`, `FROM` and `FINAL` U rows are gone; `entity: INLINE` grew to 71
diffs in 14 files (the visibility lines no longer swallow the INLINE methods into one skipped run): Task 4. The new M lines are
mostly fields of XPP classes (`Entities MissingInNew ...|Field|...`), which the adapter does not map yet: Task 7.

Task 4: the baseline diff touches 16 paths, all in `RECLASSIFIED` (+73 M, -18 U, -12 V); `adapter-output.tsv` 64 changed lines
(editor and walker hash of the same 16 files), no CRASH. Oracle C1: 5 disagreements (12 fixed, 0 new). Gate view: in-scope U 20,
M other than `xsparser:*` 178, V 4, gate FAIL. The `entity: INLINE` U rows are gone; the remaining XPP U rows are file-level
`METHOD Class:Name` / `ACCESS METHOD Class:Name` implementations (Task 5) and one `LENGTH` line in C667. The new M lines are
`Entities MissingInNew` (45 Method, 14 Class, 5 Field) and 9 `Blocks`/`Locals MissingInNew` of inline bodies: files that were
unsupported before are compared now, and the adapter does not map the XPP nodes yet (Task 7).

Task 5: the baseline diff touches 4 paths, all in `RECLASSIFIED` (C667, R825, R885, R889: +11 M, -7 M, -6 U, -4 V);
`adapter-output.tsv` 16 changed lines (editor and walker hash of the same 4 files), no CRASH. Oracle C1: 1 disagreement (C970,
foreign-dialect; 4 fixed, 0 new). Gate view: in-scope U 3 (Harbour only), M other than `xsparser:*` 182, V 0, gate FAIL. No XPP U
row is left. The 11 new M lines are cascade: `Entities MissingInNew` of the file-level methods (EntityBuilder does not map
`XppMethodSyntax` yet) and R825 `main` whose span now runs to the end of the file, as the unmapped methods behind the class no
longer end it the way the skipped entities did (Task 7).

Task 6: no corpus file has an XPP class without ENDCLASS, so `baseline.tsv` and `adapter-output.tsv` are unchanged (runner:
baseline new 0, changed 0, fixed 0; Oracle C1: 1 disagreement (C970), 0 new). Gate view as after Task 5: in-scope U 3, M other
than `xsparser:*` 182, V 0, gate FAIL.

Task 7: the runner on the old baseline gave baseline new 71, changed 0, fixed 115, A lines new 53; `--update-baseline --accept "**"`
then new 0, changed 0, fixed 0. `git diff -U0 baseline.tsv` touches 17 paths, all in `RECLASSIFIED` (+71 M, -115 M, +53 A; file
w/lf); `adapter-output.tsv` 34 changed lines (editor and walker hash of the same 17 files), no CRASH. Oracle C1: 1 disagreement
(C970), 0 new. Gate view: in-scope U 3 (Harbour), M other than `xsparser:*` 129, V 0, gate FAIL.

## W1 result

After Task 7 (commit `6062145780`, baseline in the following commit) the XPP files have U 0, V 0 and M 142: 13 attributed to known
quirks (Q13 6, Q3/Q12 4, Q47 2, Q82 1) and 129 non-quirk (126 unattributed, 3 cascade). Harbour U 3 / M 0 / V 0 (C910, unchanged).
Outside the reclassified files U/M/V are 0 and no baseline line or adapter hash changed.

The adapter mapping (EntityBuilder, XPP nodes only): the class as Kind Class with ClassType XPP and XsParser's BlockTokens (the
modifiers, the token behind CLASS, ENDCLASS); one Field per VAR name, one Method `<name>_declaration` per declared name, a Property
`<name>_declaration` per ACCESS/ASSIGN declaration line, a Method (Access/Assign) per inline method; the visibility of the last
section; single-line members extend over the following lines without entity (visibility lines), as XsParser's next-entity WithEnd
does. File-level methods are attached after the walk as `XsParser.FindXPPClass` (ClassName ignoring case, else the last XPP class,
else the scope; Modifiers from the class's `<name>_declaration`, none when there is none). The class is no incremental container
(OI-164); the attach records travel with the fragments.

Remaining non-quirk M lines by cause (the quirk candidates for Task 8, none catalogued yet):

| # | Cause | M | Files |
|---|---|---:|---|
| 1 | XsParser reads every METHOD line of the XPP dialect with ParseXppMethodImplementation, so the methods of a Core-style class (CLASS ... END CLASS) get Modifiers.None (and would be attached to an earlier XPP class); the adapter keeps their modifiers | 33 | C904, the five XSharp.XPP.Tests files |
| 2 | XPP property lines (`ACCESS [ASSIGN] [CLASS] METHOD x`), `INLINE ACCESS/ASSIGN METHOD` and file-level `ACCESS/ASSIGN METHOD` / `CLASS METHOD` give no XsParser entity (IsStartOfEntity needs an identifier behind ACCESS/ASSIGN/CLASS; ParseXppMethodInLine expects METHOD behind INLINE [CLASS|STATIC]); the old side has Access blocks on those lines, the member before extends over them and an implementation finds no declaration | 35 | C667, R825, R885, R895, R924 |
| 3 | EXPORTED: keeps the previous visibility in XsParser (EXPORTED is no modifier for ParseVisibilityAndModifiers, the line is a statement); the adapter gives Public (modifiers, sourceCode of the members and of their implementations) | 26 | C667, R889 |
| 4 | Pre-existing, not class related: locals of the XPP dialect keep the AS clause in their expression and get USUAL (C667 14; probe `LOCAL b := a > 0 AS LOGIC`: USUAL, expression `a > 0 AS LOGIC`); UDC locals (R835 2, R895 1); a `var x := ...` local in an XPP method (R885 1); C968 ENDSEQUENCE block token (1) | 19 | C667, C968, R835, R885, R895 |
| 5 | The old dump's locals under the first names of a multi-name METHOD line (`METHOD init, add`): XsParser ends them before they start (Q13 (1) shape, the span lines are already `xsparser:Q13`), so ParseLocals reads a wrong interval | 8 | R889 |
| 6 | `INLINE NEW METHOD ToString()` is read by XsParser as the declaration `ToString_declaration` (ParseXppMethodInLine returns none at NEW, the line is parsed again from NEW); the adapter builds the inline method; Init's end cascades | 5 | C960 |
| 7 | Q4 across ENDCLASS when the next entity has the same parent (a file-level implementation of the class): the existing `oldStopPastParentEnd` condition looks for an END block token, an XPP class has ENDCLASS | 3 | R889 (also the two Q4 values in the Task 7 tests) |

## W2. Quirk catalogue, gate run, Gate 0

### W2.1 Numbers

| Step | Commit | XPP U | XPP M (non-quirk) | XPP V | Harbour U/M/V | Outside reclassified |
|---|---|---:|---:|---:|---:|---|
| W1 end (Task 7) | `46d1f69366` | 0 | 142 (129: 126 unattributed + 3 cascade) | 0 | 3/0/0 | U/M/V 0 |
| W2 (Task 8) | `befc6b85b5` | 0 | 130 (0) | 0 | 0/0/0 | U/M/V 0; C890, R909 +1 A line each (W2.3) |

XPP M after W2 by cause: Q94 33, Q95 31, Q96 26, Q13 14, Q98 14, Q97 5, Q3/Q12 2, Q47 2, Q82 1, Q99 1, Q101 1 (142 - 10 A - 3
matched + 1 new = 130). Ten W1 M lines are A lines now (Q4 across ENDCLASS 9, Q100 1), three are matches (the UDC locals of R835
and R895), one is new (R835 `o` expression, Q101). Harbour: the 3 C910 U lines became 3 Q3/Q12 A lines (W2.2).

Gate run (`--gate`, oracle on, final baseline): **exit 0, gate PASS**. Whole corpus: Crash 0, Unsupported 104, Allowlisted
74,445, Mismatch 1,717; baseline new 0, changed 0, fixed 0, unsupported +0/-0; A lines new 0; Oracle C1 1 disagreement (C970,
foreign), V lines new 0. Gate view: in-scope U 0, M other than `xsparser:*` 0, V 0; foreign U 84 / M 351 / V 1; invalid U 20 /
M 20 / V 0; stale invalid-code files 0, unused scope entries 0. The when-entries harness on that run: exit 0 (no unconfirmed
diff, no gone known exception). Suite: 11,131 tests, all pass (11,128 + 3 new).

The baseline commit came from one `--update-baseline --accept "**"` run (procedure of Ruling R5); the plain run before it showed
baseline new 1 (R835 Q101), fixed 13, unsupported -1 (C910), A lines new 14. `git diff -U0 baseline.tsv`: C667, C910, C968, R835,
R885, R889, R895 (reclassified) and C890, R909 (W2.3); `adapter-output.tsv`: C910 editor and walker only.

### W2.2 New-parser fixes (with tests)

Plan Step 1 (the rest of the construct list) had no XPP construct left after W1: in-scope U was already 0 for XPP, and the only
new-parser fix for a Step 1 construct was the Harbour Ctrl-Z one below (the UDC LOCAL fix came from the Step 2 line analysis).
Fix round 1 (R14): no Mismatch outside the 36 reclassified paths has a cause of `LocalsPassQuirk` (Q98–Q101), in any scope; the
cause histogram of the Mismatches outside those paths is identical at `46d1f69366` and at the W2 head.

- **Ctrl-Z end of file (C910, Harbour; `1594988225`)**: the compiler's lexer stops at a DOS end-of-file marker (0x1A) and the
  compiler ignores the rest without an error (issue #1485). The token adapter already kept the tail as SkippedTokensTrivia on the
  end-of-file token (lossless); `XsParseDiagnostics` no longer reports XS1073 for it. The 3 Unsupported lines of C910 are gone; its
  span lines are the Q3/Q12 A lines of every other last entity. Test `ParserDeclarationTests.Parse_DosEndOfFileMarker_NoDiagnostic`;
  `IncrementalTests.UnprunedMarks` (the pruned-walk oracle) applies the same exemption.
- **UDC LOCAL lines (R835, R895; `50844e79e6`)**: a `LOCAL name := ...` line that is an opaque UdcStatement because a #translate
  rule word stands in its initializer (`local o := new Example(2)` with `#xtranslate new <Exp> (...)`, `local arr := with
  Example() {...}`, `local d := $ 18/02/2022`) lost its local; the compiler declares it (the rule rewrites only the initializer) and
  so does XsParser. `LocalBuilder.AddUdcLocal` declares it for exactly that shape (LOCAL, one name, :=, no AS): the dialect's
  missing type, LocalKind As, the text after := as expression, the span from the name. Test
  `IdeAdapterTests.UdcLocalLine_DeclaresTheLocal`. Two of the three corpus locals now match; R835 `o` keeps an expression diff
  (Q101).
- Task 7 review tests: `IdeAdapterTests.XppBodies_BlocksAndLocals` (an IF block and a LOCAL inside an INLINE METHOD body and inside a
  file-level METHOD body, Blocks and LocalsByEntity, values from the XsParserBaseline dump; no diff left).

### W2.3 Change outside the reclassified files

The UDC LOCAL fix is dialect independent. In C890 and R909 (Core, in scope) the same `LOCAL arr := WITH Example() {A, B, C}` line
now gives the local `arr`; XsParser's locals of `Start` are empty there (its range is the header only, Q14a), so the local is a new
A line of allowlist entry 40 (`Locals ExtraInNew`, Q14a). No adapter hash outside C910 changed (the hashed adapter output has no
locals of these files). This departs from the global constraint "outside the reclassified files `baseline.tsv` does not change";
see the concerns in the task report.

### W2.4 Quirk catalogue (XsParser behaviour, not reproduced; evidence XsParser.prg / SourceWalker.prg and probes)

| Q | Lines | XsParser behaviour | Cause rule |
|---|---:|---|---|
| Q94 | 33 | ParseEntity sends every METHOD line of the XPP dialect to ParseXppMethod (XsParser.prg:1497-1502), which outside an XPP class reads it with ParseXppMethodImplementation: Modifiers.None (:4084) and the attach by FindXPPClass("") (:4089-4091), so a method of a Core-style `CLASS ... END CLASS` loses its visibility and, behind an earlier XPP class, would become that class's member | XPP file; a Method modifiers diff with no old modifiers whose parent is a class with ClassType other than XPP; the re-parented Missing/Extra pair (same kind, name and start; no corpus case) and its locals |
| Q95 | 31 | Ruling R10: IsStartOfEntity takes ACCESS/ASSIGN/CLASS only before an identifier (:855-863, :897-904; METHOD is no soft keyword) and ParseXppMethodInLine wants METHOD behind INLINE [CLASS\|STATIC] (:4015): the property line `ACCESS [ASSIGN] [CLASS] METHOD x` (ParseXppProperty :3850 unreachable), `INLINE ACCESS\|ASSIGN METHOD`, file-level `ACCESS\|ASSIGN METHOD C:x` (:4062-4066 unreachable) and file-level `CLASS METHOD C:x` give no entity | XPP file; an Entities ExtraInNew of an XPP-class member on such a line (no old entity on the line; CLASS METHOD only behind the class) and its locals; a Blocks MissingInNew on such a line; the span end of the entity in front of it when the old end runs over its start; the empty old modifiers of an implementation whose declaration is such a member |
| Q96 | 26 | Ruling R10: `EXPORTED` is its own XPP token and ParseVisibilityAndModifiers (:750) knows only EXPORT, so `EXPORTED:` is no entity start and the visibility before stays | XPP file; a modifiers (New has Public) or sourceCode (`PUBLIC : ` for another visibility) diff of an XPP-class member whose declaration's nearest visibility line is `EXPORTED:` |
| Q13 | +14 | (1) extended: the old dump's ParseLocals reads the interval of a first name of a multi-name METHOD line (`METHOD init, add`), which ends before it starts | XPP file; a Locals Missing/Extra whose owner `..._declaration` has OldStopBeforeStart |
| Q97 | 5 | ParseXppMethodInLine returns NULL when a modifier other than CLASS/STATIC follows INLINE (`INLINE NEW METHOD ToString()`); the loop parses the line again from NEW as a declaration `ToString_declaration`; the member before ends in front of it | XPP file; the Missing `_declaration` on an `INLINE <modifier> METHOD` line, its Extra inline partner, their locals, the span end of the entity before it |
| Q98 | 14 | SourceWalker.ParseLocals puts the SourceCode of every PP pseudo entity in front of the member's text (SourceWalker.prg:117-126) without the #if around it: C667's `#ifndef __XSHARP__ / #translate AS <type> =>` applies to the locals (USUAL, the span ends at the name, the expression keeps `AS ARRAY`); the entity pass honours the region (probe: field and function types kept) | a Locals typeName/expression/span.endColumn/span.stop diff whose line holds the match word of an old Translate entity in an `#ifndef __XSHARP__` branch before the owner (checked on the text: a directive line in an excluded branch is no DisabledTextTrivia) |
| Q99 | 1 | ParseLocals wraps the text of an XPP-class member in `CLASS x` ... `ENDCLASS` (SourceWalker.prg:128-140), so `VAR result := ""` in the body is a class-var line (`VAR WHEN InXppClass`, XsParser.prg:984), no local (R885) | a Locals ExtraInNew of a Var local on a `VAR name :=` line whose owner belongs to an XPP class |
| Q100 | 1 (A) | the VS preprocessor marks the first match word of a standard-header #command as UDC_KEYWORD (`#xcommand ENDSEQUENCE [<*any*>] => END SEQUENCE`, XbasePPCmd.xh:23, HarbourCmd.xh:24); ParseBlock files that token type (C968) | allowlist entry (children[2].token.type UDC_KEYWORD → ENDSEQUENCE); cause rule for any token.type diff with Old UDC_KEYWORD and New a standard-header command word (`XsIdeAdapter.IsStandardHeaderCommandWord`) |
| Q101 | 1 | on a line a #translate of the file matches, ParseLocals reads the expression from the preprocessed tokens: `new Example(2)` gives `new Example( 2)` with `#xtranslate new <Exp> ( [<args,...>] )`, `new Example(2)` without the rule (probe) | a Locals expression diff that differs in blanks only, on a line with the match word of an old Translate entity of the file |
| Q4 | 9 (A) | across ENDCLASS: `OldFacts.OldStopPastParentEnd` now accepts the ENDCLASS block token of an XPP class as the END token (entries 100-102); the harness formulas of entries 58-60 and 100-102 too (58-60 had 50 unconfirmed diffs in 13 XPP files since W1, all of this shape) | fact change, no new rule |

Rule placement: Q94-Q97 and the Q13 extension in `XppQuirk`, first in `CauseOf` and only for XPP files (so the cascade rule does not
take the members XsParser never builds); Q98-Q101 in `LocalsPassQuirk`, behind every earlier quirk rule and in front of the
if-region rule, for every dialect. Numbers: Q92/Q93 were named and left unused in OI-130, so the new quirks start at Q94.
Allowlist entries were added where old and new value pin the quirk exactly (Q100) and through the Q4 fact; the other quirks keep
cause rules only (as Q79-Q91), because their shape needs the class, the section line or the line form.

### W2.5 Rulings applied

- R10: the adapter keeps the XPP property/accessor/CLASS METHOD members and Public after `EXPORTED:`; Q95 and Q96 catalogue
  XsParser's behaviour.
- New-parser defects were fixed (Ctrl-Z, UDC LOCAL); XsParser behaviour became quirks; XsParser.prg is unchanged.

### W2.6 Gate 0 (Core/VO)

Release build of `XSharpSyntax.Bench` at `ac3148d52c` (code as `befc6b85b5`), `XSharp.Syntax.Bench.exe --all --net48 --seed 4711
--affinity FFFF`, two runs one after the other with nothing else running (20:57–21:33 and 21:34–22:11); the bench's AffinityGuard
held the bench and every XsParserBaseline child on 0xFFFF with EcoQoS opted out (`processCheck` ok, 11 repins per run, 0
re-opt-outs). `BenchCorpus` is unchanged (Core/VO only). Evidence: the session scratchpad `dialects\t8-bench-results.json` and
`t8-bench-results2.json` (not committed).

| Measurement (net48, 2,000 edits) | W5 (after1, the last value) | W2 run 1 | W2 run 2 |
|---|---:|---:|---:|
| **incremental p95 with diagnostics, aggregate (Gate 0 field)** | **2.215** | **2.776** | **3.103** |
| p50 with diagnostics | 0.216 | 0.234 | 0.263 |
| `WithChangedText` p95 | 1.503 | 2.371 | 2.834 |
| diagnostics only p95 | 0.144 | 0.133 | 0.148 |
| edits with a GC | 95 | 104 | 104 |
| p95 with diagnostics, edits without a GC | (not measured in W5) | 0.864 | 0.974 |
| per document p95 with diagnostics: concat-core / concat-vo | 1.864 / 3.878 | 2.273 / 3.430 | 2.398 / 4.196 |
| new-parser retained bytes (memory detail) | 341,497,512 | 344,495,448 | 344,507,736 |
| reparse outcomes | IncrementalMember 1,654, IncrementalMemberRange 227, Incremental 78, IncrementalRange 22, PreprocessorTrivia 18, NoContainingEntity 1 | the same | the same |

Gate 0 holds (< 10 ms; the D4 stop rule's 5 ms is not reached), but the field is **not within the noise of W5's 2.215 ms**
(W5's four runs spread 1.979–2.215): +0.56 and +0.89 ms. The reparse decisions are the same edit for edit and the diagnostics
part is unchanged; the edits without a GC have p95 0.86–0.97 ms. The difference is the GC tail: 104 of the 2,000 edits now see a
GC (W5: 95), so the 95th percentile (the 100th slowest edit) lies inside the GC-affected edits, where in W5 it lay just below
them; the retained trees are 0.9 % larger. Which commit since W5 (2026-10-22) moved the GC count was not bisected (each run takes
37 min); the comparison point is three weeks and several work packages old (perf step, IDE integration, colorization, OI-130 and
the Dialects 1 parser changes). A concern for the controller (task report).

## W3. VS enablement and manual check

### W3.1 What changed
- `XsIdeDocument.Supports` is true for `Core`, `VO`, `XPP` and `Harbour` (ignoring case); `FoxPro`, `Vulcan` and `XBaseNet` stay
  on `XsParser`. Test `Supports_CoreVoXppHarbour` (replaces `Supports_CoreAndVoOnly`); the doc comments of `Supports` and
  `IdeParseOptions.Dialect` say so.
- Side effect: `SkimCheck_BadArguments_ExitCode2` used `XPP` as its "unknown dialect"; it uses `FoxPro` now, and the
  `--skim-check` usage text lists `Core|VO|XPP|Harbour`.
- `XsIdeAdapter.ParseOptionsFor` already accepted the four dialects; `SourceWalker.UsesNewParser` needed no change (it asks
  `Supports`). Adapter hashes (`IdeFixtures/adapter-output.tsv`) are unchanged.

### W3.2 Build results
- Suite (Debug): 11,131 tests; the only failure of the first run was the skim-check test above, fixed; the touched test
  classes (`BenchProgramTests`, `IdeDocumentTests`, `IdeAdapterTests`: 343 tests) pass.
- `ProjectPackage2022` Release and Debug, `-p:Platform=AnyCPU`: both 0 errors. Debug deployed to the VS 2022 Exp hive
  (`17.0_1333e1baExp`, extension `XSharp VS Integration for 2022 and later, folder 3.1.1.0`). The VS 2019 `source.extension.vsixmanifest`
  was not rewritten.

### W3.3 Manual check (user, VS 2022 Exp, solution `DialectCheck.sln`; the folder is in the session scratchpad, not in the repo)
Solution: `XppApp` (Dialect XPP), `HbApp` (Dialect Harbour), `CoreApp` (Core); mapped to `Debug|Any CPU`. `XppApp\Main.prg`
holds `CLASS Counter` with `PROTECTED:`/`EXPORTED:`/`HIDDEN:` sections, `VAR`s, `SYNC METHOD Add, Doubled` (declared, implemented
at file level as `METHOD Counter:Add` / `METHOD Counter:Doubled`), `ACCESS ASSIGN METHOD Total` (file-level
`ACCESS ASSIGN METHOD Counter:Total`), `CLASS METHOD Create` (file-level `CLASS METHOD Counter:Create`) and `INLINE METHOD Reset()`.

**Option on** (Tools > Options > X# > the new-parser option; restart; open `DialectCheck.sln`):
1. Log (`%TEMP%\XSharp.Intellisense\`): lines `XSharpClassifier.ParseAsync new parser v=N` appear for `XppApp\Main.prg` and
   `HbApp\Main.prg` (before this task they were absent; no `XsParser` fallback lines for them).
2. Navigation bar, type dropdown: `Counter` (and the global scope with `Start`); member dropdown for `Counter` lists the
   variables, `Add`, `Doubled`, `Total`, `Create`, `Reset` and the same `Foo_declaration` twins that the old path shows for a
   declared plus implemented method (`Add_declaration`, `Doubled_declaration`, ...). Compare with the option off.
3. Expected differences from the old path (ruling R10, not failures): XPP property lines (`ACCESS ASSIGN METHOD Total`),
   `INLINE ACCESS/ASSIGN`, file-level `ACCESS/ASSIGN METHOD` and file-level `CLASS METHOD` become members with the new parser
   (`XsParser` never reaches them); members after `EXPORTED:` are Public (`XsParser` leaks the previous visibility, here
   `PROTECTED`). Check the visibility icons of `cName` (public with the new parser) and `nSecret` (hidden).
4. Outlining: `CLASS ... ENDCLASS`, the file-level methods and `INLINE METHOD` collapse; keyword matching on IF/ENDIF inside
   `Counter:Total`.
5. Tree colors (classification of keywords, `EXPORTED:`, `VAR`, `INLINE`, `SYNC` as keywords, not identifiers).
6. Typing: in the class header (add `FROM Object`, change the name), inside `INLINE METHOD Reset()` (add lines), inside a
   file-level method (add lines, insert a new `METHOD Counter:Foo()`): dropdowns and outlining follow, log shows
   `incremental=True` where the edit is inside one member.
7. Delete `ENDCLASS`: the class runs on to the end of the file or to the next entity that cannot be a member (the file-level
   methods stay outside), no hang or error; retype `ENDCLASS`: the tree is as at the start.
8. Harbour (`HbApp`) and Core (`CoreApp`): dropdowns, outlining and typing work; a `CLASS ... END CLASS` and a `PROPERTY` are
   listed.
9. Completion of locals in `Start` (`oCounter:`) and Goto Definition on `Counter` still work.

**Option off:** restart with the option unticked; no `new parser` lines in the log for any of the three projects; dropdowns,
outlining and colors as before this change (the old path's list from item 2); `XSharp.Syntax.Ide` is not loaded.

### W3.4 Result
Manual check passed (user, 2026-11-04, VS 2022 Exp, deploy of `9740458525`). The log shows `XSharpClassifier.ParseAsync new
parser v=N` for `XppApp\Main.prg` with no fallback or error line. Dropdowns, outlining, colors, typing in the class header, the
inline method and the file-level methods, `ENDCLASS` deleted and retyped, `HbApp`, `CoreApp` and option off: as expected.

Two observations, neither a regression of the new parser:
1. The navigation bar puts the `HIDDEN:` line under `Reset` (the inline method above it). Both parsers give `Reset` the range
   up to the line before the next member (`XsParserBaseline`: lines 19–22), so this is the old behaviour.
2. Member completion from outside the class (`oCounter:` in `Start`) lists only the `System.Object` members. The cause is the
   code model's rebuild of the type from the database (`XSourceTypeSymbol.GetTypeSource`), not the parser; it affects both
   parsers. Recorded as OI-167 for the X# developers (user decision 2026-11-04).

## Final review

Whole-branch review (`75ce444711..67753813f4`): "with fixes", one important finding and five minors. Fixed:

| Finding | Fix | Commit |
|---|---|---|
| Important: `XppClassScanMayReach` looked only into containers that contain the edit position. An END-less VO-style `CLASS` inside an earlier `BEGIN NAMESPACE` in an XPP file is decided by tokens of a later `FUNCTION` (`IsXppClassAt` does not stop at `END NAMESPACE`), so typing `INLINE`, `EXPORTED:` or `ENDCLASS` there gave incremental != full parse | Reproduced (3 namespace rows red). The check now also recurses into namespaces and types in front of the position (XPP only). The STRUCTURE/INTERFACE shape does not reproduce: the nested-type scan does not balance the outer END line against an END-less `CLASS`, so the `CLASS` line ends the outer type and the class is its sibling, which the old rule covered. Its rows stay as guards | `6df18e94d0` |
| XPP random edits: the stride sample hardly hits the 32 XPP files | `Corpus.XppRandomEdits`: 100 seeded edits (seed 20261104) over the XPP files: deletes, random characters and XPP class words at line starts. No divergence (also none in an exploratory 3,000-edit run of the same generator) | `756e4aa1d6` |
| Minor: empty `XppImplementations` lists per fragment and per builder on the Core keystroke path | Allocated on first use; a fragment without any returns a shared empty array | `5c8043d60b` |
| Minor: `XppClassScanEvents` looked behind the range end on the new side only | Both sides bounded at the range end; test `XppClassScanEvents_BoundedAtRangeEnd` | `411b9e6409` |
| Minor: `ApplyXppAttachRule` O(implementations x entities) per `Join` | Note at OI-164 | docs commit |
| Minor: report Status row, OI-162/163 targets | Updated | docs commit |

Deferred: `SkimCheck.CanonicalDialect` duplication. After the fixes: suite 11,246 pass; gate PASS (in-scope U 0, M other than
`xsparser:*` 0, V 0; baseline new 0, changed 0, fixed 0; `baseline.tsv` and `adapter-output.tsv` unchanged).

## Appendix: RECLASSIFIED

The 36 repo-relative paths whose parse dialect changed in W0 (dialect, path):

```
Harbour	src/CompilerTests/Applications/C583/Prg/C583.prg
Harbour	src/CompilerTests/Applications/C608/Prg/C608.prg
XPP	src/CompilerTests/Applications/C667/Prg/C667.prg
XPP	src/CompilerTests/Applications/C904/Prg/C904.prg
Harbour	src/CompilerTests/Applications/C910/Prg/C910.prg
XPP	src/CompilerTests/Applications/C960/Prg/C960.prg
XPP	src/CompilerTests/Applications/C962/Prg/C962.prg
XPP	src/CompilerTests/Applications/C963/Prg/C963.prg
XPP	src/CompilerTests/Applications/C968/Prg/C968.prg
XPP	src/CompilerTests/Applications/R825/Prg/R825.prg
XPP	src/CompilerTests/Applications/R826/Prg/R826.prg
XPP	src/CompilerTests/Applications/R832/Prg/R832.prg
XPP	src/CompilerTests/Applications/R835/Prg/R835.prg
XPP	src/CompilerTests/Applications/R844/Prg/R844.prg
XPP	src/CompilerTests/Applications/R885/Prg/R885.prg
XPP	src/CompilerTests/Applications/R888b/Prg/R888b.prg
XPP	src/CompilerTests/Applications/R888/Prg/R888.prg
XPP	src/CompilerTests/Applications/R889/Prg/R889.prg
XPP	src/CompilerTests/Applications/R895/Prg/R895.prg
XPP	src/CompilerTests/Applications/R896/Prg/R896.prg
XPP	src/CompilerTests/Applications/R897/Prg/R897.prg
XPP	src/CompilerTests/Applications/R899/Prg/R899.prg
XPP	src/CompilerTests/Applications/R904/Prg/R904.prg
XPP	src/CompilerTests/Applications/R905b/Prg/R905b.prg
XPP	src/CompilerTests/Applications/R905/Prg/R905.prg
XPP	src/CompilerTests/Applications/R906/Prg/R906.prg
XPP	src/CompilerTests/Applications/R912/Prg/R912.prg
XPP	src/CompilerTests/Applications/R913/Prg/R913.prg
XPP	src/CompilerTests/Applications/R923/Prg/R923.prg
XPP	src/CompilerTests/Applications/R924/Prg/R924.prg
Harbour	src/Runtime/XSharp.Harbour.Tests/GeneralTests.prg
XPP	src/Runtime/XSharp.XPP.Tests/ClassCreateTests.prg
XPP	src/Runtime/XSharp.XPP.Tests/MiscTests.prg
XPP	src/Runtime/XSharp.XPP.Tests/StringTests.prg
XPP	src/Runtime/XSharp.XPP.Tests/XppDataObjectTests.prg
XPP	src/Runtime/XSharp.XPP.Tests/XppStringFunctionTests.prg
```

Files with a changed baseline line (24): C667, C904, C960, C962, C963, C968, R825, R835, R885, R888, R888b, R889, R895, R896,
R905, R905b, R906, R912, R924 and the five XSharp.XPP.Tests files.

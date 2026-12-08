# XSharp.Syntax.Diff — parser differential runner

Compares what today's IDE parser (`XsParser` in `XSharp.CodeModel`) and the new parser (through the
`XSharp.Syntax.Ide` adapter) produce for every file of the Core/VO corpus: entities, blocks and locals.

## Build

From the repository root (needs an installed X# for the X# projects, and a trailing backslash on `SolutionDir`):

```
msbuild src\Compiler\src\Compiler\XSharpSyntax.Diff\XSharpSyntax.Diff.csproj -restore "-t:BuildOldSide;Build" -p:Configuration=Debug -p:Platform=AnyCPU "-p:SolutionDir=<repo>\src\\"
```

The stand-alone solution `src\XSharpSyntax.slnx` holds the four syntax projects (`XSharpSyntax.Ide`, `.Diff`, `.Bench`, `.Tests`) and
`XSharpCodeAnalysis`; it is not part of `Master.slnx` or `Compiler.slnx`. Build all of it with
`msbuild src\XSharpSyntax.slnx -restore -p:Configuration=Debug -p:Platform=AnyCPU` (the platform must be `AnyCPU`, no space). It needs an
installed X#: `XSharpSyntax.Bench` builds `XsParserBaseline.xsproj` with the installed X# MSBuild targets, so `XsParserBaseline.exe` (and
through it `XSharpSyntax.Tests`) is built with the installed X# compiler. The solution does not build the old side (`BuildOldSide` above).

`BuildOldSide` builds the old side from this branch:

- `XSharp.VSParser` (`XSharpCodeAnalysis\XSharpVSParser.csproj`) and `XSharp.CodeModel`
  (`src\VisualStudio\XSharpCodeModelXs\CodeModel.xsproj`) into `Artifacts\Shared\<Configuration>\`. The runner's old side
  must use these two DLLs from this branch, not an installed or older copy; `CodeModel.xsproj` builds to
  `Artifacts\Common\<Configuration>\` and the target copies it to `Shared`.
- `XsParserBaseline.exe` (`XSharpSyntax.Bench\XsParserBaseline`) into `Artifacts\bin\XsParserBaseline\<Configuration>\`.

`Build` builds the runner into `Artifacts\bin\XSharpSyntax.Diff\<Configuration>\net9.0\`. After a change to the new
parser or the adapter, `Build` alone is enough; after a change to `XsParser` or the code model, run `BuildOldSide` again.

## Run

```
Artifacts\bin\XSharpSyntax.Diff\Debug\net9.0\XSharp.Syntax.Diff.exe --out <dir>
```

Options: `--files <glob>` (repo-relative, e.g. `"src/Runtime/XSharp.Core/**"`), `--allowlist <file>` (default
`XSharpSyntax.Diff\allowlist.json`; absent = empty), `--baseline <file>` (the key-set baseline, default
`XSharpSyntax.Diff\baseline.tsv`; a missing file is a setup error unless `--update-baseline` or `--self-check`), `--update-baseline` (rewrites the baseline, see below), `--accept <glob>` (only with
`--update-baseline`: also takes over the new, changed and unsupported+ entries of the matching files), `--self-check` (compares the
old dump with itself; must give zero differences), `--threads <n>` (degree of parallelism of the per-file new-side parse and
comparison, an integer of at least 1, default the processor count; the report and `new\*.json` do not depend on it),
`--no-oracle` (skips oracle C1 for a quick local run, see below), `--oracle-allowlist <file>` (default
`XSharpSyntax.Diff\oracle-allowlist.json`; absent = empty), `--scope <file>` (the corpus scope, default
`XSharpSyntax.Diff\scope.json`; the default file absent = empty, see "Scope"; an explicitly given file that does not exist is a setup
error), `--gate` (a gate run, see "Gate view"; not with `--no-oracle` or `--self-check`), `--corpus core-vo` (the only corpus),
`--write-lists` (only writes `corpus-list.txt`, the selected files as the old side's list, and `scope.tsv`, path, scope class
and reason, to `--out`; the input of `XsParserBaseline colorseam <list> <outdir> - scope=<scope.tsv>`; nothing is compared).

The run starts `XsParserBaseline.exe dump` once for all files, from the repository root, with
`DEVPATH=Artifacts\Shared\<Configuration>\` so that the dev-built `XSharp.VSParser` is loaded instead of the GAC copy with the
same identity; it stops when `dump-info.json` is missing or shows a GAC path. The new side is parsed in process, in parallel
(`--threads`); the results are merged in corpus order and the baseline is classified afterwards, sequentially. Per file, these become a Crash diff and the run continues: a missing or unreadable old JSON, an old JSON whose `path`
is not the file at that list index, an exception in the adapter, an exception in the comparer, an exception in the oracle. When `dump-info.json` counts a
different number of files than the run compared, the report header says so.

## Scope

The runner compares every
file of the corpus, but classifies each as `in-scope`, `foreign-dialect` or `invalid-code`. Gates A and C1 apply to the
in-scope files; the other two classes keep their frozen `U`/`M`/`V` lines in the baseline (new, changed and unsupported+
entries still fail the run) and have their own table in the report.

- **foreign-dialect**: the Dialect of the file's project is `FoxPro`, `XBasePP`, `XPP` or `Harbour` (any case), or `scope.json`
  lists the file as foreign. `Vulcan`, `XBaseNet`, `Core` and `VO` projects are in scope.
- **invalid-code**: `scope.json` lists the file, with the reason (compiler crash tests, a file that is invalid for the dialect
  it is compared as). Valid only while the oracle says ANTLR error and new parser error; a verdict other than error/error is a
  stale entry (see below).
- **in-scope**: everything else, including a file in no project.

The project dialect is `CorpusFiles.ProjectDialectFor` (`XSharpSyntax.Shared\CorpusFiles.cs`; the parse dialect,
`DialectFor`, is unchanged):

- `src\CompilerTests\Applications\<app>\...`: the `Dialect` of the app's entry in `xSharp Tests30.viproj`
  (the entry whose `Folder` is the app folder; the viproj spells XBase++ as `XBasePP`); null when there is none.
- `src\Runtime\...`: the nearest folder above the file that holds an `*.xsproj`. Its project is the first `*.xsproj` of that
  folder (ordinal, ignoring case) that is not a `.Next` twin, else the first one. The file belongs to the project when one of
  the project's `<Compile Include="...">` items names it (resolved against the project folder, ignoring case; wildcard and
  `$(...)` includes list nothing); otherwise it is in no project (null; the FoxPro script
  `XSharp.VFP.UI\FoxProClassMembers\dumpMembers.PRG` lies in the folder of `XSharp.VFP.UI.xsproj`, which does not compile it).
  The dialect is the first `<Dialect>` element of that project (runtime xsproj files spell XBase++ as `XPP`); null when it has none.
- anything else: null.

`scope.json` is a JSON array of `{ "files": glob, "class": "foreign-dialect" | "invalid-code", "reason": text }` (all
mandatory; the glob is over repo-relative paths as in the allowlist; the first matching entry decides and wins over the
project dialect; a malformed file is a setup error, exit 2). The initial entries are the FoxPro script folder
`src/Runtime/XSharp.VFP.UI/FoxProClassMembers/**` (foreign) and the invalid code of C461, C469, C861 and
`Applications/Tester/Prg/tester.prg`. Two failures apply to every run (not to a self-check): an `invalid-code` file of the run
whose oracle verdict is not error/error (`staleInvalidCode`; not checked with `--no-oracle`), and a scope entry that matches no
file of the corpus (`unusedScopeEntries`). The second is checked against the whole corpus file list (for an explicit file list,
that list), not against the run's files: a `--files` or fixture run never fails on files it did not see; it only reports the
entries it did not use ("Scope entries unused in this run").

## Gate view

Every diff row and every oracle row of `report.json` has a `scope` (`in-scope`, `foreign-dialect`, `invalid-code`), and
`report.json` has a top-level `gate` object: `inScopeUnsupported` (in-scope `U`), `inScopeMismatchByCause` (in-scope `M` per
cause), `inScopeV` (in-scope oracle disagreements the oracle allowlist does not cover), `foreign` and `invalid` (`U`, `M`, `V` of
those classes), `staleInvalidCode` (files), `unusedScopeEntries` (indexes), `oracleRan`, `partial`, `pass` and `verdict`. `U` counts Unsupported diffs, `M`
Mismatch diffs (not the frozen allowlisted ones) and `V` the files whose verdicts differ outside the oracle allowlist.
`report.md` shows the same in the section "Gate view" after "Oracle": the numbers per class, the in-scope mismatches by cause,
the criteria, the scope bookkeeping and the foreign-dialect and invalid-code files that carry `U`, `M` or `V` lines.

`gate.pass` holds when the in-scope `U` is 0, every in-scope `M` has a cause `xsparser:*` and the in-scope `V` is 0, the oracle
ran (Gate C1 is judged on its verdicts; without them the in-scope `V` would count as 0) and the run covers the whole corpus. A run
with `--files` is partial (`gate.partial`): its verdict is `PARTIAL` when it meets the criteria, never `PASS`; a run without the
oracle says `FAIL (no oracle ...)`. `--gate` together with `--no-oracle` or `--self-check` is a usage error (exit 2). A plain run's
exit code does not depend on it. `--gate` makes the run exit 1 unless `gate.pass`, in addition to every other failure of a
plain run (crashes, new/changed/unsupported+ entries, new/changed V lines, stale invalid-code files, unused scope entries); the
report's "Exit code" line shows the result. The last wave task uses it.

## Allowlist

`allowlist.json` is a JSON array of entries: `files` (glob over repo-relative paths, mandatory), optional `area`
(`Entities`, `Blocks`, `Locals`), `entityKind`, `field`, `rule` (`MissingInNew`, `ExtraInNew`, `Value`), `old` and `new`
(.NET regexes over the whole value), `delta` (integer: matches only when old and new are both integers and old - new == delta,
e.g. `"delta": 1` for an offset XsParser shifts by one), and a mandatory `reason` naming the XsParser quirk (`Qn`). Entry 89 is Q45
(VOSTRUCT `interfaces` old and new empty, no `when`), entries 90–95 are Q3/Q12 for the last VODefine / VOGlobal of a file
(`oldIsLastEntity`), entry 96 is Q47 (no `when`), and entries
97–105 are the end quirks Q3/Q12 at the end of the file, Q4 past the parent's END line and Q20 in excluded code (one entry per span end
field, `oldIsLastEntity` + `oldStopAtEof`, `oldStopPastParentEnd`, `oldStopInExcludedCode`). An entry matches
a diff when all given conditions hold; the first matching entry wins, so the order of the entries matters.

`when` is an optional array of predicate names over the **old** element of the diff (`OldFacts`, built lazily per file only when
an entry has `when`). All listed predicates must hold (AND). An unknown name, a name that is not allowlistable, or a value that
is not a non-empty array of strings is a setup error (exit 2). An entry with `when` must also set `area` and either `field` or
a `rule` of `MissingInNew`/`ExtraInNew`: facts on a Locals diff are evaluated on the owner entity, so without that restriction
the entry would allowlist every diff of every entity with the property. Allowlistable predicates (XsParser quirks):

- `oldIsLastEntity`: the old entity is the last one in old order that is not a pseudo entity (include, define, command, translate).
- `oldNextIsPseudo`: the next old entity is a pseudo entity (the old end line of the entity runs into the preprocessor line).
- `oldNextHasOtherParent`: the old parent path is not empty and the next old entity has a different one.
- `oldStopBeforeStart`: the old entity's `span.stop` is lower than its `span.start`.
- `oldLocalUnnamed`: a Locals diff whose old local has no name.
- `oldSetCallBlock`: a Blocks diff whose old block is a `SET(` call, not a property setter.
- `oldSetCallValueLocal`: a Locals diff whose old local is `Value` inside a `SET(` call block of the owner.
- `lineShiftIsPrefixNewlines`: a Locals `span.startLine`/`span.endLine` diff that equals the number of line breaks in the
  preprocessor/attribute prefixes XsParser's SourceWalker puts before the locals.
- `oldHasXmlDoc`: the old entity has XML documentation comments.
- `oldEndsBeforeNextType` (Q5): the old entity is a type of XsParser's types loop (incl. Namespace) whose end is
  column 0 of the line before the next such type (`span.stop` = next start − 1). It checks the old side only (allowlist
  entries 74–76): the new value of such a diff is guarded by the frozen A lines of the baseline, not by this fact.
- `oldNamespaceWithoutEnd` (Q26): the old entity is a BEGIN NAMESPACE without END tokens.
- `lineEndBeforeNextXmlDoc` (Q19): a `span.stop`/`span.endColumn` diff; the next old entity has XML documentation,
  only blanks and comments follow the old stop on its line, and New − Old is the distance to the end of the line break.
- `oldCustomAttributesWithTrivia` (Q34): the old entity's `customAttributes`, without leading white space, does
  not start with `[`: XsParser puts the trivia of the first `[` (doc comments, comments, `#region` lines) in front of the
  attribute text (allowlist entry 82; the new value is frozen by the A line). Entry 82 also pins both values:
  `old` `^(\s|//|/\*|#)[\s\S]*\]$` (starts with white space, a comment or a `#` line and ends with `]`) and `new`
  `^\[[\s\S]*\]$` (attribute lists only); both end with `\]\z` (the matcher anchors with `\z` anyway).
- `oldStopAtEof` (Q3/Q12): the old entity's `span.stop` is at or after the last non-blank character of
  the file, and that character's line is not an `#endregion`, `#endif` or `#include` line (a member that ends at such a
  directive in front of END CLASS, or at the `#endif` of a region at the end of the file, is another quirk). Entries 97–99
  combine it with `oldIsLastEntity`.
- `oldStopPastParentEnd` (Q4): the old entity has a parent type with an END block token, its
  `span.start` lies before and its `span.stop` at or after the first non-blank character of the line of the parent's last END
  token (a member declared behind END CLASS with a CLASS clause, C653/C660, is not the quirk). Unlike
  `oldNextHasOtherParent` (entries 58–60) it does not depend on the next entity (R890: the member's next entity is its local
  procedure).
- `oldStopInExcludedCode` (Q20): the old entity's end line is a line of excluded code, or an
  `#endif` line whose last non-blank line above is one, and only excluded, preprocessor, blank or comment lines lie between it
  and the entity's last line with an active token (at or after its start line). Excluded and active are the preprocessor's
  verdict as XsParser runs it: `XsIdeAdapter.PreprocessedText` (`XSharpSyntax.Ide`, internal) lexes the source in IDE mode
  with the old file's dialect and the file's path for `#include`, and a line is excluded when a non-blank character of a
  `DisabledTextTrivia` lies on it. `OldFacts` runs it on first use, only for a file whose old end line lies inside or at
  the close of a textual `#if` region (`OldFacts.Build` takes the file's absolute path for that).

`parentKeyDiffers`, `oldStartsWithAttribute`, `insideIfRegion`, `containsIfRegion`, `enumMember`, `oldHasCustomAttributes`,
`oldNamespacePopped`, `onlyTriviaBeforeNextXmlDoc` (Q19: only blanks, line breaks, `;` and comments lie between
the old end and the next entity, which has XML documentation) and `oldLastTypeToEof` (Q5: the old entity is the last
type of XsParser's types loop, has no END block token, and its old end is at or after the last non-blank character of the file) describe new-parser
issues or quirk shapes that need the whole file: they exist for cause attribution only and cannot appear in `when`. `oldStartsWithAttribute` and `oldHasCustomAttributes` are no longer used by the attribution (the `attributes` cause is
retired).

### Confirmation harness

`tools/when-entries-harness.py` is the standing check of the `when` entries :

```
python -I -B src\Compiler\src\Compiler\XSharpSyntax.Diff\tools\when-entries-harness.py <run-dir> <repo-root>
```

(`-B` keeps a `__pycache__` out of the repository; `-I` keeps the script folder off `sys.path`.) For every Allowlisted diff
of an entry with `when` it counts X (matched) and Y (confirmed by the entry's formula, computed from the diff's values, the
old and new dumps and the source text, not with the runner's predicates) per entry and entity kind, prints the diffs that
are not confirmed, and exits with 1 when one is neither confirmed nor a known exception, a `when` entry has no formula, or
a known exception is stale (`gone`: the run no longer produces it; delete it from `KNOWN_EXCEPTIONS` and the table below).
`--allow-gone` (before the two arguments) turns the last rule off for a run of a partial corpus that cannot produce every
known exception; the full-corpus run of a wave never uses it.
Every wave's corpus task runs it and must reach X = Y for all `when` entries up to the known exceptions. A new `when`
entry needs its formula in the harness.

Known exceptions (`KNOWN_EXCEPTIONS` in the script, one line per file, entry, key and field with the quirk that explains
it; printed as `known`, they do not fail the run; one the run no longer produces is printed as `gone` and fails it unless
`--allow-gone`). All are XsParser end
quirks that an entry written for another quirk takes first (first match wins):

| File (under `src/Runtime/`) | Entries | Key | Quirk |
|---|---|---|---|
| `XSharp.VFP.UI/OptionGroup.prg` | 34, 36, 38 | `OptionGroup\|Method\|Button\|0` | end at the `#include` line before END CLASS |
| `VOSdkTyped/.../Drawing/EllipseObject.prg`, `PieObject.prg`, `RectangleObject.prg` | 44, 49, 54 | the last constructor | runs over an `#ifdef DONOTINCLUDE` region and ends at its `#endif`, not at EOF |
| `XSharp.RT/Types/Usual.prg` | 58, 60 | `__Usual\|Operator\|IMPLICIT\|22` | Q14(a): header range before a `#command` line |
| `XSharp.VFP.UI/TextBox.prg` | 42 | `TextBox\|Property\|SelText\|0` | Q14(a) delta form on a multi-line property before `#include` |
| `VOSDK/.../Report_Classes_SDK/Structures.prg` | 58, 60 | `CQMQUERYFILE\|Field\|iQryFileType\|0` | Q19: the next VOSTRUCT has `///` doc |
| `VOSDK/.../Win32_API_Library_SDK/WinNT.prg` | 58, 59, 60 | `_WINLARGE_INTEGER\|Field\|r8\|0` | Q20/Q21: an `#ifdef __VULCAN__` member behind it |
| `XSharp.RT/Types/ArrayBase.prg`, `Binary.prg`, `Currency.prg`, `WinBool.prg`, `WinDate.prg` | 44, 49, 54 | the last constructor | Q11: end at the `#endregion` line before END CLASS/STRUCTURE, not at EOF (ArrayBase has no endColumn diff) |
| `XSharp.VFP.UI/Column.prg` | 34, 36, 38 | `Column\|Method\|OnEditingControlShowing\|0` | Q11/Q14(a): end at the `#include` line before END CLASS, as OptionGroup |

Output in `<dir>`: `old\` (one JSON per file plus `dump-info.json`), `new\`, `report.md` (header with commit, corpus, file count,
excluded fields, the two old-side DLLs with their timestamps, allowlist and baseline; totals; the baseline results with the new
entries by cause, every new, changed and unsupported+ entry and its source excerpts, the new and changed frozen allowlisted
diffs separately ("allowlisted, frozen"), fixed and stale per file; the oracle C1 verdicts, see below; the mismatches by cause with their three largest classes;
crashes; unsupported constructs; the command lines (the new side's opaque UDC lines by the word that
accounts for them, the first match word of a `#command`/`#translate` rule or the first token of an unknown command, with the
lines, files and in-scope lines); the first 20 mismatches per field with source excerpts; unused allowlist entries) and
`report.json` (all diffs, each Mismatch and frozen Allowlisted diff with its baseline result `new`, `changed`, `known` or
`stale`, each Mismatch with its `cause`; a `baseline` object with the fixed entries (`fixed`, `fixedAllowlisted`), the
unsupported changes and the stale files, and with the oracle `baseline.oracle` with the `new`, `changed` and `fixed` V lines;
a top-level `oracle` array with the verdicts of every checked file; a `commandLines` array with `word`, `ruleWord`, `lines`,
`files`, `inScopeLines`).

Every Mismatch gets one cause (`CauseAttributor.cs`; first rule wins): `xsparser:Q41`/`xsparser:Q38` (an
Entities Missing/Extra pair of a partial class part spelled differently, or of a generic explicit interface member, and the
locals of their owners), `xsparser:Q67` (the Entities Missing/Extra pair of a method behind a Q67
stray END, global for XsParser and a member of the type for the new side, and the locals of both owners), `cascade`,
`xsparser:Q34` (customAttributes with XsParser's leading trivia), the quirks an `#if` region around the diff's
line does not explain: `xsparser:Q20` (a span end in excluded code, `oldStopInExcludedCode`; and the MissingInNew of XsParser's
`(Global Scope)` Namespace entity, which XsParser adds to a file without entities, when the preprocessor excludes all of the
file's code), `xsparser:Q75` (that `(Global Scope)` entity of a file without code), `xsparser:Q3/Q12` (a span end of the
last entity with `oldStopAtEof`) and `xsparser:Q21` (an xmlComments/startOfXmlComments diff whose new doc comment lies above
excluded code in front of the entity), then `if-region`,
`xsparser:<quirk>` (Q26, Q3/Q12, Q14a, Q4, Q13, unnamed-local, Set(, Q17, Q19, Q5, the type-text quirks Q22, Q23, Q24,
Q27, Q28, and Q39/Q32 (a nameless old parameter: varargs `...` or a keyword name such as `record`), Q40 (a trailing blank in
member constraints), Q16 (a local's expression cut at a comma behind `<`/`>` or swallowing its AS clause), and
Q42 (a lone END of an accessor block), Q43 (GLOBAL CONST without Const on the first declarator), Q44 (a _DLL entry point
or ordinal behind the DLL name), Q46 (the namespace of a VOSTRUCT/UNION behind an END-less one), Q48 (a member line that
XsParser takes as a field and the adapter keeps as a statement: its source line is STATIC plus a name, a static local; a
PRIVATE/PUBLIC name line in a type member's body is a field on both sides, as the runner parses without the memvar
option), Q49 (a parameter declared with IS), Q50 (an initializer cut at IS) and Q51 (the end column of an
entity ending behind a multi-line comment), and the statement quirks: Q14c (a Blocks ExtraInNew FOR block
on a `FOR LOCAL`/`FOR VAR`/`FOR IMPLIED` line), Q54 (a block whose old last child is a one-word `ENDFOR`/`ENDSEQUENCE`/`ENDTRY`
on its own line: that child missing, or closed true → false), Q74 (a PP_text block of `TEXT ... ENDTEXT` whose
PP_endtext follows a line continuation: that child missing on the old side, or closed false → true), Q66 (an unclosed old command
block, a UDC_KEYWORD block or a `SET name` line's Set block without a new block at its start, and the children /
closed diff of an enclosing block it lies in, in front of the lost child of that index (a command block behind the lost
keyword does not explain it); an unclosed `SET(` call block there gives the cause `xsparser:Set(`), Q52 (a missing local `TO` and the adapter's local on a `CATCH TO`
line), Q53 (an extra local on a CATCH line where the old owner has none and the old blocks a Catch child on that line), Q55
(an extra local on a `BEGIN USING`/`BEGIN FIXED` line), Q57 (an extra local x on a line with `IS NOT T VAR x`), Q64 (a local's
typeName when its old line opens a block lambda), Q59 (a Locals diff of a non-local-function owner whose old locals of that
name include one inside a new LOCAL FUNCTION/PROCEDURE of the owner), Q47 (blockTokens[0] INIT/EXIT vs PROCEDURE/FUNCTION),
Q62 (a LocalFunc/LocalProc namespace whose New is the enclosing namespaces plus Old), Q65 (a parameters[k] diff whose old
default value is the new one plus `)` or IN/OUT/REF; also the entity's typeName when that rest holds `) AS` and the
new type), Q67 (a span end or new END token diff of a type without old END tokens whose old end line is followed by an
`END <member>` line) and Q73 (the MissingInNew of an old Structure on a `COPY STRUCTURE` command line, and a span end
diff of the entity whose next old entity it is), Q68 (an unclosed old Global block on a `GLOBAL::` statement line, and the
children / closed diff of an enclosing block, as for Q66) and Q69 (tuple types: the header fields behind a tuple parameter or
return type XsParser does not read, a local's tuple typeName and the local's other diffs); Q4 also covers a member whose next
old entity is its local function and whose old end lies at or after the parent type's END token, and any span end
with `oldStopPastParentEnd`), behind all of these the residue rules: Q4 (the namespace form: an
entity that starts inside a BEGIN NAMESPACE whose old end lies at or after the namespace's END token and whose new end lies before it,
the memberless-class ends), Q26 (the file-wide form: a `NAMESPACE x` without BEGIN and END tokens that a global member pops, the types
behind it without namespace), Q46 (also for a type of any kind behind an END-less VOSTRUCT/UNION), Q16 (the split form: the local that
XsParser starts at the comma behind the cut expression, and the occurrence shift it causes), Q79 (a block in the result text of a
`#command`/`#translate` directive or its continuation lines), Q73 (a block's lost children around XsParser's COPY STRUCTURE entity), Q80
(a member line XsParser reads as a statement, its entity keyword opening an old block: the new entity, that block and the old end of the
entity before it that runs over the line; the mechanism is checked too: the name right behind the entity keyword has at least four
characters and is or abbreviates a `#translate` first match word of the standard header, `__DBF` of `#translate __DBFIELDS__`), Q15 (a new END block token of an END line with a non-comment rest, `END CLASS<TAB>1`), Q31 (the
FIXED field of `FIXED [DIM] name` and the new field of that name), Q81 (an Old that is the lexer text of New: digit separators dropped,
doubled quotes collapsed; and a local's span end by the length difference of its expressions) and Q82 (an endColumn lower by the `;`
delimiters of the old end line and the blanks behind them, with equal span.stop), `enum`, `cascade` (the entity's end, or its END block tokens, runs over a
following entity the new side does not see), `if-contains`, `unattributed`.

The external VO code bases changed
the order and added rules, each proved by an `IdeFixtures\oi130_*.prg` fixture with a real XsParser golden
(`CauseFixtureTests`): `if-region` runs behind every quirk rule (S1; it only says where a diff is); S2, the locals occurrence
shift, gives the locals of one owner and name that a quirk-dropped or quirk-added local shifts the cause of that root, when all
roots have the same `xsparser:*` cause; Q42 for an ENUM closed by a lone END (before `cascade`: the members behind it), the END
token of a property, event or enum closed by a lone END; new quirks Q83 (the blocks around a LOCAL FUNCTION, and the CATCH local
of a TRY around one: XsParser clears its block stack at every entity start), Q84 (locals, and a Value local's type, from an
excluded `#else` branch: ParseLocals lexes the member alone), Q85 (an old span end over directive lines, excluded code and
trivia), Q86 (over DECLARE lines), Q89 (a deconstruction `VAR (a, b) :=` declares no local), Q90 (keywords as names: `FOREACH
field`, a member named `abstract`, a statement starting with `event:`) and Q91 (the last top-level member holding a LOCAL FUNCTION
keeps its header range and has no locals); widened Q14c (the LOOP of a FOR LOCAL as a child of the enclosing loop), Q16 (the field
form, a comment or continuation before the comma, the split form on a continued line), Q22 (the comma form, `>>` losing the
return type and parameters, the declarator from the rest of a cut type, a tuple with a generic inside a generic, `interfaces`), Q23
(a qualified name behind a generic), Q50 (IS NOT, a logical rest, an expression body), Q53 (a STATIC LOCAL behind a middle
keyword line), Q59 (local function owners), Q64 (`DELEGATE (...) {}` AS T), Q69 (tuples inside generics), Q71 (OUT on a continued
line, IS T VAR x on a VAR line), Q81 (a leading U+FEFF), Q82 (the columns of `;`-separated enum members) and `unnamed-local` (the
declarators beside it). The sibling rule also replaces `if-region`/`if-contains`. Q87, Q88, Q92 and Q93 are not used: their
cases turned out to be Q22 and Q16.

`enum` comes after the quirk
rules; the `attributes` cause is retired (attribute lists are nodes); the `member-kind`
cause is retired (VOSTRUCT/UNION members are parsed, no member-kind Mismatch is left). Rule details: Q41 needs
the keys to split into the same number of `|` segments, the parent segments to differ by case only, every other segment to
be equal and the old parent type to be partial (`isPartial`); the Q19 continuation form (`onlyTriviaBeforeNextXmlDoc`)
needs the new end above the next entity's XML doc block (its `startOfXmlComments` line when set, else its start); Q14a also
covers an entity followed by a USING (added without WithEnd like the preprocessor lines); Q5 also covers the last type of the
file without END line extended to its end (`oldLastTypeToEof`); Q39 also covers the calling convention; Q43 needs a
`GLOBAL CONST` source line, Q51 an old end column beyond the old end line (including its line break). Further rule details: the Q14a USING form needs the old range to be the header (endLine − startLine at most the
line breaks of the old SourceCode; for the Locals form also an owner without old locals); the Q5 EOF form needs the new end at
or after the start of the type's last old child entity; the Q16 cut form needs more opening than closing brackets in Old; Q50
needs the old element's start line to hold Old, IS and the type; Q53 needs the extra local to be the name of its CATCH line
(`CATCH [TO] name`); Q62 needs New to be the new namespace of the local function's type, ".", Old. The
cause does not change the classification or the exit code: when the attribution of a file throws, its Mismatches get the
cause `attribution-error` and the report's cause section lists the file and the exception.

## Baseline

`baseline.tsv` is a key-set baseline:
plain text, one tab-separated entry per line, sorted, so that a baseline update diffs line by line. `F` lines hold the SHA-256 of
each file (text with LF line ends), `M` lines one Mismatch diff each (identity: path, area, rule, key, field; the old and new values
are stored to detect a change), `U` lines the number of Unsupported diffs per file and construct.

`A` lines freeze the diffs allowlisted by an entry **with** `when` (entries 33–88, 90–95 and 97–105): same fields, escaping and sorting as `M` lines
(`A <tab> path <tab> area <tab> rule <tab> key <tab> field <tab> old <tab> new`). A `when` entry only checks the old element and
usually has no `new`/`delta`, so without the A line a change of the new parser's value on such a diff would pass unnoticed. A
lines are classified with the same algorithm as `M` lines, as a separate key set: a frozen diff whose identity has no A line is
new, one with a different old or new value is changed (both fail the run), an A line the run no longer produces is fixed; stale,
`--update-baseline`, `--accept` and the crash exclusion work as for `M` lines. Diffs allowlisted by an entry without `when`
(entries 0–32, 89 and 96, which constrain old and new by `old`/`new`/`delta`) are not in the baseline. Adding a `when` entry later turns
Mismatches into frozen diffs: the run reports their M lines as fixed and the frozen diffs as new until the files are accepted
(`--update-baseline --accept <glob>`).

A run classifies its Mismatch, Unsupported and frozen Allowlisted diffs against the baseline, only for the files of the run (a
`--files` run never reports entries of other files as fixed):

- **new**: a mismatch whose identity is not in the baseline (or more often than the baseline has it); fails the run;
- **changed**: identity in the baseline, old or new value different; fails the run;
- **unsupported+**: a construct new in a file, or its count higher; fails the run;
- **fixed**: a baseline mismatch the run no longer produces; does not fail (the baseline can shrink);
- **unsupported−**: a construct's count lower, or the construct gone; does not fail;
- **stale**: the file's hash differs from its `F` line, the file is not in the baseline, or a baseline file is no longer in the
  corpus; all diffs and entries of a stale file are only listed. A missing baseline file is a setup error (exit 2), not an empty
  baseline; with `--update-baseline` it starts from an empty one, so every file is stale and taken over.

A file with a crash (old side, new side, comparer or oracle) is not compared with the baseline: its entries count as nothing, an update
keeps them unchanged, and the report lists it as "Not compared (crash)"; the crash itself fails the run.

`--update-baseline` rewrites the baseline: stale files are taken over completely (removed files dropped), fixed entries removed,
unsupported counts lowered. It never takes over a new or changed entry of an unchanged file; `--accept <glob>` does that for the
matching files, so accepting a regression is explicit and per file. With `--files`, only the files of the run are touched. The
exit code is computed against the updated baseline, read back from disk.

Exit code: 0 when there is no crash and no new, changed (M, A or V) or unsupported+ result, no stale invalid-code file and no
unused scope entry (see "Scope"), and with `--gate` a passing gate view; 1 otherwise (self-check: any difference);
2 for usage or setup errors (including a missing or malformed baseline or oracle allowlist, an explicitly given scope file that
does not exist, `--accept` without `--update-baseline` and `--gate` with `--no-oracle` or `--self-check`).

## Oracle C1

Oracle C1 checks that ANTLR and the
new parser agree whether a file has a syntax error. `XsOracle.Check` (`XSharpSyntax.Ide`) lexes and preprocesses each file once,
with the compiler's preprocessor and the IDE side's parse options, and gives the same preprocessed token stream to
`XSharpParser.source()` (SLL, then LL after a `ParseCanceledException`, as the compiler does) and to the new parser in
`XsParseMode.Compiler`. Lexer and preprocessor errors do not count. The verdict per parser is `ok` or `error`; where a parser
reports an error, the token ordinal of its first error is recorded. The ordinals are only reported (equal, different, one side
only), not compared by the gate.

The oracle runs in every run, in the same parallel per-file loop as the new side; the results are merged in corpus order, so the
output does not depend on `--threads`. An exception in the oracle (a crash of either parser) is a Crash diff of that file
(`oracle (XsOracle.Check): <type>: <message>`); the file is excluded from the baseline classification like every crashed file. A file with any crash (either side, comparer or
oracle) is not compared: its verdicts are not in the oracle table or `report.json`, and it does not mark an allowlist entry as used.
Self-check runs no oracle.

`V` lines (`V <tab> path <tab> antlr <tab> new`) hold the files whose verdicts differ and that the oracle allowlist does not
cover. They are classified like `M` lines: a disagreement without a V line is new, one whose verdicts differ from its V line is
changed (both fail the run), a V line of a compared file that agrees now is fixed. Stale files, crashed files, `--update-baseline`
and `--accept` work as for `M` lines: a stale file's V line is replaced by the run's verdicts, a removed file's V line is dropped,
a crashed file's V line is kept verbatim, and a new or changed V line is only taken over with `--accept`.

`oracle-allowlist.json` is a JSON array of known, reasoned disagreements: `files` (glob over repo-relative paths), `antlr` and
`new` (`ok`/`error`, different from each other) and `reason` (e.g. "ANTLR accepts X wrongly"), all mandatory; optional
`newFirstDiagnostic` (the new parser's first diagnostic, exact text) narrows an entry to that one fact of the file. The
first entry whose glob and verdicts match a file's disagreement wins; an allowlisted disagreement is not a V line. A malformed
file is a setup error (exit 2). The report lists the unused entries.

`--no-oracle` skips the oracle for quick local runs; gate runs always run it (`--gate --no-oracle` is a usage error). Such a run neither classifies nor changes the V
lines: `--update-baseline` keeps all of them verbatim, also those of fixed, stale or removed files. The next `--update-baseline`
with the oracle drops the V line of a removed file: a V line whose file has no `F` line, is not in the run and is covered by
it (a corpus run whose `--files` glob, if any, matches the path) counts as removed.

`report.md` has a section "Oracle" after "Baseline": the files per verdict pair, the disagreements (allowlisted, new, changed,
fixed), the first-error ordinals, the new, changed and fixed files each with its first source line, and the unused oracle
allowlist entries. `report.json` has a top-level `oracle` array (`file`, `antlr`, `new`, `antlrFirstError`, `newFirstError`,
`newFirstDiagnostic`, `allowlistIndex`; null where there is none; `newFirstDiagnostic` is `XS<code> <message>` of the new parser's
first diagnostic by minimum start) and `baseline.oracle` (`new`, `changed`, `fixed`, each `{file, antlr, new}`).

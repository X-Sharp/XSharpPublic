# Phase 1 Diff Run 1: IDE View of XsParser against the New Parser, Core/VO Corpus

| | |
|---|---|
| **Status** | First committed report of the differential runner (sub-project 1, Task 9, after review fix round 1) |
| **Date** | 2026-10-13 (first run 2026-10-12) |
| **Spec** | `2026-10-11-parser-phase1-diff-runner-design.md` (§4 comparison rules, §5 report, §7 done criteria) |
| **Branch** | `feature/parser-phase1-diff`, measured commit `1d6a4a1034` (both adapter fixes of this task included; allowlist and ratchet as committed with this report) |
| **Corpus** | Core/VO, 2,358 files (1,227 CompilerTests + 1,131 Runtime; one file more than the spike's 2,357, ruling R1) |
| **Old side** | `Artifacts\Shared\Debug\XSharp.VSParser.dll` (2026-10-12 17:41:57) and `XSharp.CodeModel.dll` (17:42:01), built from this branch (`BuildOldSide`) |
| **Evidence** | `phase1-evidence/diff-run-1/`: `report.json.gz` (all 139,841 diffs of the final run, gzipped, ruling R27), `report.md` of the same run, `self-check.md` |

## 1. Result

**The runner completes on all 2,358 files with zero crashes on both sides. After triage it returns exit code 0 against the committed ratchet of 15,170 mismatches.**

| Final run (`1d6a4a1034`, allowlist of 33 entries, ratchet 15,170) | Diffs |
|---|---:|
| Crash | 0 |
| Unsupported (grammar gaps of the new parser, §4) | 79,276 |
| Allowlisted (XsParser quirks, §5.2) | 45,395 |
| Mismatch (in the ratchet, §6) | 15,170 |

- **Self-check** (old dump against itself, same commit): 0 differences over 2,358 files, 164 s. The dumper and the matching are deterministic.
- **Two adapter fixes** (§5.1): entities with their own END line now follow XsParser's end rule, also before a USING line. About 330 span diffs per field were the adapter's fault.
- **Every mismatch has a decision** (§5, appendix A): 9,207 (61 %) are the unsupported-parent cascade (ruling R29), 2,385 (16 %) other new-parser issues, 3,170 (21 %) XsParser bugs the allowlist format cannot express (ruling R28), and 408 (3 %) are rests that could not be attributed to one cause; they are an explicit "investigate" item for sub-project 2 (§7 item 11).
- **The largest single new-parser issue** is `CLASS XSharp.Foo`: qualified type names in a type declaration cost 4,173 mismatches inside the cascade, because every member and local of such a class gets a different key (§7 item 1).
- **The 89-local line shift** that Task 8 saw is an XsParser bug (Q17): `SourceWalker.ParseLocals` counts each prefix it puts before the member source as one line, also when the prefix (a class header after an attribute line with `;`) has several. The formula explains 1,427 of the 1,430 line shifts exactly (§5.6).

## 2. Runs

Commands, from the repository root (build: `src\Compiler\src\Compiler\XSharpSyntax.Diff\README.md`):

```
Artifacts\bin\XSharpSyntax.Diff\Debug\net9.0\XSharp.Syntax.Diff.exe --self-check --out <scratch>\self2
Artifacts\bin\XSharpSyntax.Diff\Debug\net9.0\XSharp.Syntax.Diff.exe --out <scratch>\run1
Artifacts\bin\XSharpSyntax.Diff\Debug\net9.0\XSharp.Syntax.Diff.exe --update-baseline --out <scratch>\run6
Artifacts\bin\XSharpSyntax.Diff\Debug\net9.0\XSharp.Syntax.Diff.exe --out <scratch>\run7
```

| Run | State | Unsupported | Allowlisted | Mismatch | Exit | Wall time |
|---|---|---:|---:|---:|---:|---:|
| run 1 | `5fbc504fc3`, no allowlist | 80,769 | 0 | 61,205 | 1 | 455 s |
| run 2 | first adapter fix, allowlist v1 (30 entries) | 79,276 | 44,046 | 16,519 | 1 | 455 s |
| run 3–5 | allowlist v2 (33 entries), first ratchet 15,155 | 79,276 | 45,410 | 15,155 | 0 (run 5) | 471 s |
| run 6 | `1d6a4a1034` (USING fix), entries 30/31 narrowed to `src/Runtime/**`, `--update-baseline` | 79,276 | 45,395 | 15,170 | 0 | 837 s |
| **run 7** | **same, plain run (the evidence)** | **79,276** | **45,395** | **15,170** | **0** | 570 s |
| self2 | `--self-check`, same commit | 0 | 0 | 0 | 0 | 164 s |

Run 1 to run 2: the first adapter fix removed 2,133 diffs; 1,493 of them had been Unsupported (end diffs of methods that contain an opaque statement such as TRY), 640 Mismatch. Run 5 to run 6: narrowing entries 30/31 moved 15 diffs from Allowlisted to Mismatch (3 span.stop, 12 span.endColumn in CompilerTests); the USING fix changed no corpus diff. The self-check report lists all 33 entries as unused, which is expected (no diffs). The old side takes 150–180 s of a run (one `XsParserBaseline dump` process), the new side and the comparison 310–400 s (sequential, R13; machine load varied).

## 3. Totals per field

Mismatches per field, run 1 against the final run (indexes folded: `parameters[*]`):

| Area, field | Run 1 | Final | Decision (what removed or explains the run-1 diffs; the final column is the residual, which is not allowlisted, see appendix A) |
|---|---:|---:|---|
| Locals span.start | 18,237 | 3 | allowlist Q10 (delta 1) |
| Locals span.stop | 18,237 | 10 | allowlist Q10 (delta 1) |
| Entities parameters[*].paramKind | 3,562 | 5 | allowlist Q1 |
| Entities ExtraInNew | 2,860 | 2,860 | cascade, attributes, `#if` (§5.4) |
| Locals ExtraInNew | 2,700 | 2,700 | cascade, `#if` (§5.4) |
| Entities MissingInNew | 2,488 | 2,488 | cascade, ENUM, member kinds (§5.4) |
| Entities span.stop | 2,416 | 1,179 | adapter fix, allowlist Q6/Q14/Q19, rest XsParser Q3/Q4 (§5) |
| Entities span.endColumn | 2,401 | 1,165 | as span.stop |
| Locals MissingInNew | 2,187 | 2,187 | cascade (§5.4) |
| Locals span.startLine / endLine | 1,430 / 1,430 | 23 / 23 | allowlist Q17 (delta 1, 2); delta ≥ 3 b-nx |
| Entities span.endLine | 1,402 | 1,171 | as span.stop |
| Blocks ExtraInNew | 386 | 386 | `#if` regions (§5.4) |
| Locals localKind | 383 | 0 | allowlist Q2 |
| Entities sourceCode | 165 | 165 | attributes (§5.4) |
| Entities span.start / startLine | 134 / 134 | 134 / 134 | attributes |
| Entities customAttributes | 129 | 129 | attributes |
| Entities callingConvention | 116 | 3 | allowlist Q18 |
| Blocks MissingInNew | 64 | 64 | XsParser: `Set(` read as SET block (53) |
| all other fields | 344 | 341 | §5.5 |
| **Total** | **61,205** | **15,170** | |

The first 20 mismatches of every field, with source excerpts from both sides, are in `phase1-evidence/diff-run-1/report.md`. No allowlist entry is unused in the final run.

## 4. Unsupported constructs

317 constructs, 79,276 diffs (identical in all runs from run 2 on). The 25 largest (files, diffs):

| Construct | Files | Diffs |
|---|---:|---:|
| entity: DEFINE | 215 | 28,621 |
| attributes in MethodDeclaration | 148 | 15,004 |
| entity: VOSTRUCT | 111 | 6,773 |
| entity: PROPERTY (multi-line or indexed) | 214 | 3,623 |
| attributes in FunctionDeclaration | 71 | 3,218 |
| entity: ENUM | 69 | 2,940 |
| entity: USING | 732 | 2,922 |
| entity: _DLL | 74 | 2,490 |
| unexpected 'VAR' in IfStatement | 202 | 1,095 |
| TRY | 205 | 828 |
| unexpected 'SELF' in MethodDeclaration | 17 | 760 |
| entity: OPERATOR | 26 | 750 |
| attributes in ClassDeclaration | 116 | 664 |
| SWITCH | 187 | 615 |
| BEGIN SEQUENCE | 32 | 511 |
| entity: BEGIN NAMESPACE | 426 | 433 |
| unexpected '<' in MethodDeclaration | 56 | 392 |
| attributes in PropertyDeclaration | 27 | 385 |
| entity: modifiers + name (file-wide variable) | 42 | 367 |
| unexpected '<' in LocalDeclarationStatement | 57 | 344 |
| entity: GLOBAL | 115 | 339 |
| unexpected '<' in FieldDeclaration | 84 | 304 |
| unexpected 'AS' in ForStatement | 23 | 293 |
| unexpected 'IMPLEMENTS' in ClassDeclaration | 109 | 279 |
| unexpected '<' in FunctionDeclaration | 18 | 270 |
| the other 292 constructs | | 5,056 |

`entity: DEFINE` alone is 36 % of the unsupported diffs: one `VODefine` entity each, mostly in a few VO SDK header files. By files, `USING` (732), `BEGIN NAMESPACE` (426), `PROPERTY` (214), `DEFINE` (215), `TRY` (205) and `VAR` in IF (202) are the most widespread.

## 5. Triage

Mismatch class = area × rule × field (indexes folded) × entity kind. The final run has **66 classes with 10 or more mismatches (14,796 diffs) and 99 smaller ones (374 diffs)**. Appendix A has one row per class of 10 or more with its decision (split into parts where a class mixes causes); appendix C lists the allowlisted classes with their entry ids. Decisions: **fixed** (adapter), **allowlisted** (entry ids), **b-nx** (an XsParser bug that the entry format cannot express narrowly; in the ratchet, ruling R28), **cascade** (unsupported-parent cascade, ruling R29), **new-parser bug** (§7 item), **unattributed — investigate** (§7 item 11). The quirk ids Q1–Q19 are defined in appendix B.

### 5.1 Adapter fixes (fixed)

| Class (run 1) | Count | Fix | Evidence |
|---|---:|---|---|
| Entities span.stop / endColumn of Method, Constructor, Function, Class whose old end is the EOS after their own END line (`END METHOD`, `END CONSTRUCTOR`, `END FUNC`, memberless `CLASS … END CLASS`) | ≈ 330 per field | Commit `66c459b24b`: an entity with its own END line that another entity follows directly ends at the EOS of that line. XsParser ends it at the END line's second token (`WithEnd(Lt2)`, XsParser.prg:343-350), but the next entity applies `WithEnd(tokenBefore)` to the last entity of the EntityList (XsParser.prg:250-268), the rule the adapter already mirrors for entities without END line (Q11/R20). Not applied when an enclosing END line (Q4) or a pseudo-entity comes first. | Fixture `IdeFixtures/end_lines.prg` with its golden. |
| Same rule before a USING line (found by the extended fixture, no corpus diff) | 0 | Commit `1d6a4a1034`: a skipped USING line blocks the rule like a pseudo-entity (ParseUsing adds to the EntityList without WithEnd). A skipped declaration that XsParser parses as an entity (BEGIN NAMESPACE, INTERFACE, …) counts as a following entity. | `end_lines.prg` now also has END FUNCTION before USING and before BEGIN NAMESPACE; golden regenerated with the dump. `XSharp.Syntax.Tests`: 8,687 passed. |

Consumers: entity ranges feed outlining and `RegisterEntityBoundaries`, and `FindMemberAtPosition` uses the interval, so the EOS rule is what the IDE sees today for every member that another member follows.

### 5.2 Allowlist (allowlisted)

`src/Compiler/src/Compiler/XSharpSyntax.Diff/allowlist.json`, 33 entries, every one with a reason. Matches in the final run:

| Entries | Quirk | Field | Narrowed by | Matches |
|---|---|---|---|---:|
| 0, 1 | Q10 | Locals span.start, span.stop | delta 1 | 36,461 |
| 2–5 | Q17 (§5.6) | Locals span.startLine, endLine | delta 1, delta 2 | 2,814 |
| 6 | Q2 | Locals localKind | old As, new Is | 383 |
| 7 | Q1 (also Clipper constructors, Q18) | Entities, any field | old 0, new As | 3,557 |
| 8 | Q18 | Constructor callingConvention | old empty | 113 |
| 9–29 | Q6/Q14(b) | Include, Define, Undefine, Command, XCommand, Translate, XTranslate: span.stop, endLine, endColumn | entity kind | 718 |
| 30, 31 | Q19/Q14(a) | Entities span.stop, endColumn | delta -2 (CRLF), files `src/Runtime/**` | 1,346 |
| 32 | Q13 (2) | Class namespace | old one segment, new dotted | 3 |

The breadth of entries 2–5, 9–29 and 30–31, and what they could swallow, is in §8.1.

### 5.3 XsParser bugs the entry format cannot express (b-nx, ruling R28)

These are XsParser bugs, not reproduced by the adapter (ruling R18). An allowlist entry matches file, area, kind, field, rule, value patterns and a constant delta; each of these needs a structural condition (the next entity, the end of the file, the element's own range), so a narrow entry is not possible. They stay in the ratchet, listed here as XsParser bugs.

| Quirk | Classes (final run) | Diffs | Evidence |
|---|---|---:|---|
| Q4: the last member of a class that another entity follows ends at the EOS after END CLASS (58 of them: a memberless class before END NAMESPACE and another entity) | span.stop / endLine / endColumn of Method, Constructor, Access, Assign, Property, Field, Class | 2,441 | `WithEnd(tokenBefore)` on the last entity crosses the END line (XsParser.prg:250-268); fixtures partial.prg, end_lines.prg |
| Q3/Q12: the last entity of a file is extended to EOF | same fields | 406 | XsParser.prg:420-434 |
| Q14(a): an entity followed by a pseudo-entity keeps its header range | same fields, Function mostly | 87 | ParsePPLine adds without WithEnd (XsParser.prg:176-178) |
| Q14(a) for locals: the member's range is header-only, so `ParseLocals` sees no body and XsParser has no locals | Locals ExtraInNew | 30 | e.g. C369, C478, C890 |
| `Set(Set.Path, x)` starts a SET accessor block (53 Blocks MissingInNew) and adds the implicit `Value` local of a SET accessor (29 Locals MissingInNew) | Blocks MissingInNew, Locals MissingInNew | 82 | ParseBlock XsParser.prg:1144-1158; `Value` local XsParser.prg:1029-1041 |
| Q17 with a prefix of 3 lines or more (long `#command` prefixes) | Locals span.startLine / endLine | 46 | formula of §5.6, deltas 3–62 |
| Q13 (1): the first of several field declarators ends before it starts | Field span fields | 42 | C803, C806 |
| XsParser emits a local without a name (e.g. FoxPro `LOCAL ARRAY a(3)`, C837) | Locals MissingInNew | 34 | old key `…\|local\|\|0` |
| Q19 outside `src/Runtime` (the narrowed entries 30/31 no longer cover it) | span.stop | 2 | |
| **Total** | | **3,170** | |

### 5.4 New-parser issues (cascade and new-parser bug)

| Row | Diffs | Cause |
|---|---:|---|
| **Unsupported-parent cascade** (ruling R29; §7 item 1) | **9,207** | A member or local whose entity key differs because its parent type is not parsed or parsed differently: qualified type names, skipped INTERFACE/STRUCTURE/CLASS headers (members become global), nested types, generic type declarations, and the locals of entities that are themselves missing or extra. 4,549 entity diffs (Entities ExtraInNew/MissingInNew), 4,658 locals diffs (Locals ExtraInNew/MissingInNew). Breakdown in §7 item 1. |
| Attributes continued with `;` before the entity (§7 item 2) | 1,167 | Attributes are skipped tokens, so the entity starts at its modifiers and has no CustomAttributes: span.start/startLine/startColumn, sourceCode, customAttributes, span ends of the element, and 297 ExtraInNew members (an old entity of the same kind and name starts at an attribute) |
| `#if`/`#ifdef` not evaluated in IDE mode (§7 item 3) | 1,003 | 756 elements inside an excluded region (Entities/Locals/Blocks ExtraInNew, 384 of the 386 Blocks ExtraInNew), and 247 diffs of elements that contain an `#if` region (230 entity values, 17 locals: alternative headers, parameter lists, ends) |
| ENUM members missing (§7 item 4) | 111 | ENUM is a skipped entity |
| Member kinds without grammar (§7 item 5) | 104 | multi-line PROPERTY, EVENT, OPERATOR, DESTRUCTOR, VOSTRUCT members whose diffs do not overlap the skipped region |
| **Total** | **11,592** | |

The rules R21/R22 classify by the element's own span, so the cascade counts as Mismatch (ruling R29: classification kept, one labelled row). Items 2–5 do not overlap the cascade.

### 5.5 Unattributed rests and smaller classes

- **Unattributed — investigate** (§7 item 11): 408 diffs. 254 lie in 31 classes of 10 or more (named in appendix A and §7 item 11), 154 in 49 classes under 10. Typical examples: parameter span/type diffs of methods with unusual headers, `AS VOID` dropped from a constructor header, outer-class blockTokens lost (18 of the 26 in classes that contain a nested class), Q16-like expression splits, a `USING x := y` line swallowing the following NAMESPACE line in recovery (Menu.prg), classes after a namespace-level FUNCTION or VOSTRUCT losing their namespace in XsParser (Class namespace, 11).
- **Classes under 10 occurrences:** 99 classes, 374 diffs (154 of them unattributed, the rest attributed by the same rules as above). By field: Entities MissingInNew 25 (6 classes), blockTokens[*].start/line 21/21, Locals MissingInNew 17, Entities span.startLine/start 16/16, sourceCode 15, customAttributes 15, Locals span.endColumn 14, parameters[*].span.* 14 each, parameters[*].typeName 13, Locals expression 12 (Q16 and a related comma split, e.g. `IIF(x, a > 0, b < 0)`), Locals span.stop 10 (local matching shifted by one extra or missing local), parameters[*].name 10, startOfXmlComments 8, others below 8.

### 5.6 The line shift of locals (Task 8's 89 locals)

`SourceWalker.ParseLocals` parses only the member source. In front of it, it puts the SourceCode of every preprocessor or attribute entity before the member (SourceWalker.prg:114-117, `++nLines`) and, for a member of a `Kind.Class` owner, the class header (SourceWalker.prg:125-128, `nLines += 1`). It then moves the locals back by `startLine -= nLines` (SourceWalker.prg:128, 140). Each prefix counts as one line. When a prefix's SourceCode has more lines, XsParser puts the locals that many lines further down than they are:

- DbcSupport.prg: `[DebuggerDisplay("{ObjectType,nq} {Name}")];` before `CLASS DbcDatabase` makes the class SourceCode two lines; every local of every DbcDatabase member is one line late.
- Check over run 1: for every member, predicted shift = newlines in the class SourceCode + newlines in the SourceCode of the PP/attribute entities before it. It equals the observed shift for 1,427 of the 1,430 line diffs. The other 3 are locals matched to a different local (an extra local on one side shifts the occurrence index); one of them has a shift of 2 and is absorbed by entries 4/5 (§8.1).
- Consumer impact: completion filters locals by line (`CompletionHelpers.GetLocals`), so today a local in such a class becomes visible one line late. Decision: allowlisted with delta 1 and 2 (2,814 diffs); larger shifts (46) are b-nx.

## 6. What the ratchet holds

`ratchet.json`: `maxMismatches` 15,170. Composition (sums to the ratchet):

| Group | Diffs | Share |
|---|---:|---:|
| Unsupported-parent cascade (R29), §5.4 | 9,207 | 60.7 % |
| Other new-parser issues, §5.4 | 2,385 | 15.7 % |
| XsParser bugs not expressible as entries (R28), §5.3 | 3,170 | 20.9 % |
| Unattributed — investigate, §5.5 | 408 | 2.7 % |
| **Total** | **15,170** | |

The ratchet is a count: the runner exits 1 when the mismatches exceed `MaxMismatches` (`Ratchet.cs`); N fixed diffs and N new ones in the same run still exit 0, and `--update-baseline` can raise the number. Follow-up: a key-set baseline (one entry of file, area, key and field per mismatch, the report listing "new since baseline") would catch a swap. Sub-project 2 should see the first two groups shrink as grammar gaps close; the third group shrinks only with an allowlist that can express a structural condition (§8.2).

## 7. Sub-project 2: new-parser issues, ranked

Ranked by the mismatches they cause in the final run. No diff is counted in two items; item 1 is broken down into subsets. The items that came from the known-issues list of Tasks 1–8 are marked "(seed)" and stated in full here.

| # | Issue | Mismatches | Unsupported diffs | Notes |
|---|---|---:|---:|---|
| 1 | **Unsupported-parent cascade** (ruling R29) | **9,207** | | All key changes of members and locals caused by a parent type the new parser does not parse as XsParser does. Subsets below; fixing them shrinks this item. |
| 1a | — qualified type names in type declarations (`CLASS XSharp.Foo`, `STATIC CLASS XSharp.Conversions`) | 4,173 (1,889 entities, 2,284 locals) | `unexpected '.' in ClassDeclaration` | The class is named after the first segment. Very common in the Runtime sources. |
| 1b | — members of types the grammar skips become global (INTERFACE 851, STRUCTURE 635, CLASS with an unsupported header part — IMPLEMENTS, attributes, generics — 616, other 4) | 3,109 (2,106 entities, 1,003 locals) | ENUM 2,940, `unexpected 'IMPLEMENTS'` 279, … | |
| 1c | — locals of entities that are themselves missing or extra (unsupported or misparsed entity) | 1,275 (locals) | | Closes with 1a, 1b, 1d and the member kinds of item 5. |
| 1d | — nested types (CLASS or STRUCTURE inside a class) | 519 (488 entities, 31 locals) | | The inner type closes the outer one. |
| 1e | — generic type declarations (`CLASS Foo<T>`; XsParser names them ``Foo`2``) | 104 (56 entities, 48 locals) | `unexpected '<' in ClassDeclaration` | |
| 1f | — LOCAL FUNCTION / LOCAL PROCEDURE not parsed | 17 (locals) | | |
| 1g | — not mapped to one of the above | 10 (entities) | | |
| 2 | **Attributes are skipped tokens** (seed: "attributes are skipped tokens, CustomAttributes never filled, attributed entities overlap Unsupported regions") | 1,167 | 19,271 (`attributes in …Declaration`) | An attribute line continued with `;` changes the entity start, SourceCode and CustomAttributes. |
| 3 | **`#if`/`#ifdef` not evaluated in IDE mode** | 1,003 | | IDE mode lexes without the preprocessor; XsParser's `SourceWalker.Lex` runs it. Excluded code yields entities, locals and 384 blocks that XsParser does not see. Needs a design decision: evaluate the conditional state in IDE mode, or report excluded regions so the adapter can skip them. |
| 4 | **ENUM** | 111 | 2,940 | Enum members missing. |
| 5 | Member kinds without grammar: multi-line or indexed PROPERTY, EVENT, OPERATOR, DESTRUCTOR, VOSTRUCT/UNION members, DEFINE, GLOBAL, _DLL (seed: "Phase 0 unsupported-construct list: DEFINE, USING, _DLL, VOSTRUCT, multi-line/indexed PROPERTY, OPERATOR, attributes, …") | 104 | 42,600 (DEFINE 28,621, VOSTRUCT 6,773, PROPERTY 3,623, _DLL 2,490, OPERATOR 750, GLOBAL 339) | Mostly Unsupported already; the mismatches are members outside the skipped region. |
| 6 | Opaque statements produce no blocks (seed: "TRY, SWITCH, REPEAT, BEGIN…END, BEGIN SEQUENCE produce no blocks → Unsupported in the Blocks area") | 0 | TRY 828, SWITCH 615, BEGIN SEQUENCE 511 | |
| 7 | Statement-level gaps: `IF VAR x := …` (1,095), `FOR x AS T` (293), generic types in locals/fields/methods/functions (`unexpected '<'`, 1,310), `SELF` parameters of extension methods (760) | 0 | 3,458 | Unsupported only. |
| 8 | No namespace node (seed: "BEGIN NAMESPACE / END NAMESPACE are skipped entities; the adapter reads the namespace from skipped tokens, a stop-gap") | 0 | 433 | A `USING x := y` line can swallow the following NAMESPACE line in recovery (Menu.prg, in item 11). |
| 9 | VO class without END CLASS gets a missing-token error mark (seed: "valid VO, parsed in recovery mode; after R21 it no longer hides diffs") | 0 seen separately | | Expect span or membership diffs on VO classes; none stood out as a class in this run. |
| 10 | Intermittent `Debug.Fail` "IsCacheable" in the green-node cache (`GreenNode.IsCacheEquivalent`) under parallel test execution (seed; seen twice in Tasks 4 and 8 in `RecoveryTests.Recovery_TruncatedCorpusFiles_NeverThrow(ACE.prg, 30900)`, not reproducible alone; suspected thread-safety of a shared cache) | 0 | | The runner parses sequentially (R13). Not seen in this task's two full test runs. |
| 11 | **Unattributed rests — investigate** | 408 | | 254 in these classes of 10 or more: Entities blockTokens[*] Class (26 of 26), Locals ExtraInNew Function (23 of 88), Entities span.endColumn Method (20), span.stop Method (14), span.endLine Method (14), sourceCode Method (14), span.endColumn Class (13), Locals ExtraInNew Method (12), typeName Method (12 of 13), namespace Class (11 of 11), Blocks MissingInNew (11), sourceCode Constructor (10), Blocks children[*] (10 of 10), parameters[*] / span.stop / span.endColumn Method (9, 8, 8), span.endColumn Field (6), and 1–4 each in 14 more span/locals classes (appendix A). 154 in 49 classes under 10. Some may turn out to be XsParser bugs (the 11 Class namespace diffs look like one). |

## 8. Risks and open points

### 8.1 Breadth of the allowlist entries

| Entries | Breadth | What it could swallow | Check in this run |
|---|---|---|---|
| 2–5 (Q17) | Any locals line diff of exactly 1 or 2, all files | A real line error of the adapter of 1 or 2 lines | 1,427 of 1,430 run-1 line diffs equal the Q17 formula; entries 4/5 absorb 2 diffs that are not Q17 (SQLConnection.prg `__CheckQE` local `pFunc`, a local matching shift), the other non-formula diffs have shifts −14 and 59 and stay mismatches. |
| 9–29 (Q6/Q14(b)) | Any span.stop / endLine / endColumn diff of a pseudo-entity kind, no value pattern | An adapter error in the range of a directive | Run 1: all 244 stop diffs are Q6 (192 stop < start, 35 ending at the last default-channel token before the next real entity) or Q14(b) (17, EOF). Extended in this round: all 243 endColumn and 231 endLine diffs belong to an element that also has a stop diff, so they are the same moved ends. Not narrowable with the current format. |
| 30, 31 (Q19/Q14(a)) | span.stop / endColumn delta −2 of any entity kind in `src/Runtime/**` | An adapter end that is the last token instead of the EOS; for endColumn also Q3/Q4 ends whose column differs by 2 | Narrowed from `**` to `src/Runtime/**` (673 of the 676 Q19-type stop diffs). The kinds were not narrowed: all eight member kinds show Q19 (Field 226, Property 207, Method 134, Access 36, Constructor 29, Function 20, Assign 17, Class 7). Entry 31 still matches 17 Q3/Q4 column coincidences in `src/Runtime` (XsParser bugs as well). |
| 7 (Q1) | Any Entities value diff with old `0`, new `As` | Nothing else has these two values | Only paramKind fields carry them. |

### 8.2 Rulings applied

1. **R28 — structural XsParser bugs stay in the ratchet.** Q4, Q3/Q12, Q14(a), Q13 (1), the `Set(` block, Q17 ≥ 3 and the unnamed local (3,170 diffs) are listed in §5.3 as XsParser bugs. Follow-up: an allowlist entry condition on the old element (e.g. `oldStopBeforeStart`, `oldIsLastEntity`, `oldEndsAfterParentEnd`) would let them be allowlisted narrowly; that is a runner change outside this task.
2. **R29 — the unsupported-parent cascade keeps its classification.** The 9,207 key changes of members and locals under a parent type the new parser does not parse stay Mismatch, as rulings R21/R22 classify them, and are reported as one labelled row (§5.4) and one sub-project 2 item (§7 item 1).
3. **R27 — evidence.** `report.json` of the final run is committed gzipped (`report.json.gz`, 1.9 MB; 50.6 MB unpacked).

### 8.3 Traceability

`report.json.gz` holds every diff with file, area, category, rule, key, field, old, new, line and, for allowlisted diffs, `allowlistIndex`, so the class counts and the entry matches (§5.2, appendices A and C) can be reproduced with jq, for example:

```
jq -r '.diffs[]|select(.category=="Mismatch")|[.area,.rule,((.field//"-")|gsub("[[][0-9]+[]]";"[*]")),(if .area=="Blocks" then "-" else (.key|split("|"))[1] end)]|join(" ")' report.json | sort | uniq -c | sort -rn
jq -r '.diffs[]|select(.category=="Allowlisted")|.allowlistIndex' report.json | sort -n | uniq -c
```

The split of a class into causes (§5.3, §5.4, appendix A) is not in `report.json`. It comes from scratch scripts over the run's `old\*.json` and `new\*.json` dumps (not committed), with these rules applied in order: Locals Missing/Extra whose entity key is itself Missing/Extra → cascade; Entities Missing whose old start offset is the start of a new entity with another key (and the Extra partner) → cascade; a line inside an `#if…#endif` block → `#if`; EnumMember → ENUM; an old entity whose SourceCode starts with `[` → attributes; span ends by the next old entity: none → Q3/Q12, a pseudo-entity → Q14(a), a documented entity and stop delta −2 → Q19, a different parent → Q4; old stop < start → Q13; Blocks Missing with keyword Set and locals `Value` → `Set(`; elements whose range contains an `#if` region → `#if`; the rest → unattributed.

### 8.4 Other

- **Q17 consumer impact.** The locals line bug affects completion in today's IDE. It could be fixed in `SourceWalker.ParseLocals` by counting the newlines of each prefix.

## 9. Reproduce

From the repository root (`<repo>`):

```
msbuild src\Compiler\src\Compiler\XSharpSyntax.Diff\XSharpSyntax.Diff.csproj -restore "-t:BuildOldSide;Build" -p:Configuration=Debug -p:Platform=AnyCPU "-p:SolutionDir=<repo>\src\\"
Artifacts\bin\XSharpSyntax.Diff\Debug\net9.0\XSharp.Syntax.Diff.exe --out <dir>
```

Exit code 0 with the committed allowlist and ratchet; the report header prints the commit and both old-side DLLs with their timestamps.

## Appendix A. Mismatch classes with 10 or more occurrences (final run)

Decision parts sum to the count. "b-nx" = ruling R28 (§5.3), "cascade" = ruling R29 (§5.4, §7 item 1).

| # | Area | Rule | Field | Kind | Count | Decision (parts) |
|---|---|---|---|---|---:|---|
| 1 | Locals | ExtraInNew | - | Method | 2515 | cascade (R29, §7 item 1) 2437; #if (§7 item 3) 59; unattributed (§7 item 11) 12; b-nx Q14(a) locals 7 |
| 2 | Locals | MissingInNew | - | Method | 2102 | cascade (R29, §7 item 1) 2040; b-nx unnamed local 27; b-nx Set( 25; #if, region inside the element (§7 item 3) 7; unattributed (§7 item 11) 3 |
| 3 | Entities | ExtraInNew | - | Method | 1444 | cascade (R29, §7 item 1) 1142; attributes (§7 item 2) 187; #if (§7 item 3) 115 |
| 4 | Entities | MissingInNew | - | Method | 1143 | cascade (R29, §7 item 1) 1135; member kinds (§7 item 5) 8 |
| 5 | Entities | ExtraInNew | - | Property | 651 | cascade (R29, §7 item 1) 585; attributes (§7 item 2) 54; #if (§7 item 3) 11; unattributed (§7 item 11) 1 |
| 6 | Entities | MissingInNew | - | Property | 616 | cascade (R29, §7 item 1) 582; member kinds (§7 item 5) 34 |
| 7 | Entities | Value | span.endLine | Method | 510 | b-nx Q4 350; attributes (§7 item 2) 114; b-nx Q3/Q12 22; unattributed (§7 item 11) 14; #if, region inside the element (§7 item 3) 6; b-nx Q14(a) 4 |
| 8 | Entities | Value | span.stop | Method | 510 | b-nx Q4 350; attributes (§7 item 2) 114; b-nx Q3/Q12 22; unattributed (§7 item 11) 14; #if, region inside the element (§7 item 3) 6; b-nx Q14(a) 4 |
| 9 | Entities | Value | span.endColumn | Method | 486 | b-nx Q4 320; attributes (§7 item 2) 114; b-nx Q3/Q12 23; unattributed (§7 item 11) 20; #if, region inside the element (§7 item 3) 5; b-nx Q14(a) 4 |
| 10 | Blocks | ExtraInNew | - | - | 386 | #if (§7 item 3) 384; unattributed (§7 item 11) 2 |
| 11 | Entities | ExtraInNew | - | Field | 371 | cascade (R29, §7 item 1) 319; #if (§7 item 3) 50; unattributed (§7 item 11) 2 |
| 12 | Entities | MissingInNew | - | Field | 356 | cascade (R29, §7 item 1) 318; member kinds (§7 item 5) 38 |
| 13 | Entities | Value | span.endLine | Constructor | 255 | b-nx Q4 224; b-nx Q3/Q12 13; attributes (§7 item 2) 8; #if, region inside the element (§7 item 3) 5; unattributed (§7 item 11) 3; b-nx Q14(a) 2 |
| 14 | Entities | Value | span.stop | Constructor | 255 | b-nx Q4 224; b-nx Q3/Q12 13; attributes (§7 item 2) 8; #if, region inside the element (§7 item 3) 5; unattributed (§7 item 11) 3; b-nx Q14(a) 2 |
| 15 | Entities | Value | span.endColumn | Constructor | 249 | b-nx Q4 220; b-nx Q3/Q12 13; attributes (§7 item 2) 7; #if, region inside the element (§7 item 3) 4; unattributed (§7 item 11) 3; b-nx Q14(a) 2 |
| 16 | Entities | ExtraInNew | - | Constructor | 224 | cascade (R29, §7 item 1) 161; attributes (§7 item 2) 50; #if (§7 item 3) 13 |
| 17 | Entities | MissingInNew | - | Constructor | 168 | cascade (R29, §7 item 1) 167; member kinds (§7 item 5) 1 |
| 18 | Entities | Value | sourceCode | Method | 132 | attributes (§7 item 2) 114; unattributed (§7 item 11) 14; #if, region inside the element (§7 item 3) 4 |
| 19 | Entities | Value | span.endColumn | Property | 131 | b-nx Q3/Q12 72; b-nx Q4 39; b-nx Q14(a) 14; unattributed (§7 item 11) 4; #if, region inside the element (§7 item 3) 2 |
| 20 | Entities | Value | span.stop | Property | 119 | b-nx Q3/Q12 72; b-nx Q4 39; unattributed (§7 item 11) 4; b-nx Q14(a) 2; #if, region inside the element (§7 item 3) 2 |
| 21 | Entities | Value | span.start | Method | 118 | attributes (§7 item 2) 114; #if, region inside the element (§7 item 3) 4 |
| 22 | Entities | Value | span.startLine | Method | 118 | attributes (§7 item 2) 114; #if, region inside the element (§7 item 3) 4 |
| 23 | Entities | Value | customAttributes | Method | 114 | attributes (§7 item 2) 114 |
| 24 | Entities | Value | span.endLine | Property | 114 | b-nx Q3/Q12 72; b-nx Q4 39; #if, region inside the element (§7 item 3) 2; unattributed (§7 item 11) 1 |
| 25 | Entities | MissingInNew | - | EnumMember | 111 |ENUM (§7 item 4) 111 |
| 26 | Entities | Value | span.endLine | Access | 111 | b-nx Q4 109; b-nx Q3/Q12 2 |
| 27 | Entities | Value | span.stop | Access | 111 | b-nx Q4 109; b-nx Q3/Q12 2 |
| 28 | Entities | Value | span.endColumn | Access | 110 | b-nx Q4 104; unattributed (§7 item 11) 4; b-nx Q3/Q12 2 |
| 29 | Locals | ExtraInNew | - | Function | 88 | #if (§7 item 3) 25; unattributed (§7 item 11) 23; b-nx Q14(a) locals 21; cascade (R29, §7 item 1) 19 |
| 30 | Entities | Value | span.endColumn | Field | 87 | b-nx Q4 37; b-nx Q3/Q12 17; b-nx Q13 14; #if, region inside the element (§7 item 3) 7; unattributed (§7 item 11) 6; b-nx Q14(a) 5; b-nx Q19 1 |
| 31 | Entities | Value | span.stop | Field | 76 | b-nx Q4 37; b-nx Q3/Q12 17; b-nx Q13 14; #if, region inside the element (§7 item 3) 7; b-nx Q19 1 |
| 32 | Entities | Value | span.endLine | Field | 75 | b-nx Q4 37; b-nx Q3/Q12 17; b-nx Q13 14; #if, region inside the element (§7 item 3) 7 |
| 33 | Blocks | MissingInNew | - | - | 64 | b-nx Set( 53; unattributed (§7 item 11) 11 |
| 34 | Entities | Value | span.stop | Assign | 58 | b-nx Q4 49; b-nx Q3/Q12 7; #if, region inside the element (§7 item 3) 1; unattributed (§7 item 11) 1 |
| 35 | Entities | Value | span.endLine | Assign | 57 | b-nx Q4 49; b-nx Q3/Q12 7; #if, region inside the element (§7 item 3) 1 |
| 36 | Entities | Value | span.endColumn | Assign | 56 | b-nx Q4 47; b-nx Q3/Q12 7; #if, region inside the element (§7 item 3) 1; unattributed (§7 item 11) 1 |
| 37 | Locals | ExtraInNew | - | Constructor | 49 | cascade (R29, §7 item 1) 49 |
| 38 | Entities | ExtraInNew | - | Function | 48 | #if (§7 item 3) 42; cascade (R29, §7 item 1) 6 |
| 39 | Entities | ExtraInNew | - | Class | 45 | cascade (R29, §7 item 1) 27; #if (§7 item 3) 12; attributes (§7 item 2) 6 |
| 40 | Entities | ExtraInNew | - | Access | 43 | #if (§7 item 3) 24; cascade (R29, §7 item 1) 19 |
| 41 | Locals | MissingInNew | - | Constructor | 39 | cascade (R29, §7 item 1) 38; unattributed (§7 item 11) 1 |
| 42 | Entities | MissingInNew | - | Class | 35 | cascade (R29, §7 item 1) 35 |
| 43 | Entities | ExtraInNew | - | Assign | 32 | #if (§7 item 3) 17; cascade (R29, §7 item 1) 15 |
| 44 | Entities | Value | blockTokens[*] | Class | 26 | unattributed (§7 item 11) 26 |
| 45 | Entities | Value | span.stop | Class | 25 | b-nx Q4 25 |
| 46 | Entities | Value | span.endLine | Class | 24 | b-nx Q4 24 |
| 47 | Entities | Value | span.endLine | Function | 24 | b-nx Q14(a) 15; #if, region inside the element (§7 item 3) 7; b-nx Q3/Q12 2 |
| 48 | Entities | Value | span.stop | Function | 24 | b-nx Q14(a) 15; #if, region inside the element (§7 item 3) 7; b-nx Q3/Q12 2 |
| 49 | Entities | Value | span.endColumn | Function | 23 | b-nx Q14(a) 15; #if, region inside the element (§7 item 3) 6; b-nx Q3/Q12 2 |
| 50 | Locals | ExtraInNew | - | Assign | 23 | cascade (R29, §7 item 1) 21; #if (§7 item 3) 2 |
| 51 | Entities | Value | span.endColumn | Class | 22 | unattributed (§7 item 11) 13; b-nx Q4 9 |
| 52 | Locals | Value | span.endLine | Function | 21 | b-nx Q17 21 |
| 53 | Locals | Value | span.startLine | Function | 21 | b-nx Q17 21 |
| 54 | Entities | MissingInNew | - | Access | 19 | cascade (R29, §7 item 1) 19 |
| 55 | Entities | Value | sourceCode | Constructor | 18 | unattributed (§7 item 11) 10; attributes (§7 item 2) 8 |
| 56 | Locals | ExtraInNew | - | Access | 17 | cascade (R29, §7 item 1) 17 |
| 57 | Locals | MissingInNew | - | LocalFunc | 17 | cascade (R29, §7 item 1) 17 |
| 58 | Entities | Value | span.startColumn | Method | 16 | attributes (§7 item 2) 16 |
| 59 | Entities | MissingInNew | - | Assign | 15 | cascade (R29, §7 item 1) 15 |
| 60 | Entities | Value | typeName | Method | 13 | unattributed (§7 item 11) 12; #if, region inside the element (§7 item 3) 1 |
| 61 | Locals | MissingInNew | - | Function | 12 | b-nx unnamed local 6; b-nx Set( 4; #if, region inside the element (§7 item 3) 2 |
| 62 | Entities | Value | namespace | Class | 11 | unattributed (§7 item 11) 11 |
| 63 | Entities | Value | parameters[*] | Method | 11 | unattributed (§7 item 11) 9; #if, region inside the element (§7 item 3) 2 |
| 64 | Entities | Value | parameters[*].span.endColumn | Method | 11 | unattributed (§7 item 11) 8; #if, region inside the element (§7 item 3) 3 |
| 65 | Entities | Value | parameters[*].span.stop | Method | 11 | unattributed (§7 item 11) 8; #if, region inside the element (§7 item 3) 3 |
| 66 | Blocks | Value | children[*] | - | 10 | unattributed (§7 item 11) 10 |

## Appendix B. XsParser quirk catalogue (Q1–Q19)

Source lines refer to `src/VisualStudio/XSharpCodeModelXs/Parser/XsParser.prg` and `SourceWalker.prg` on this branch. Decision: **mirrored** (the adapter reproduces it, consumers depend on it), **allowlisted** (entry ids of `allowlist.json`), **b-nx** (an XsParser bug the entry format cannot express; in the ratchet, ruling R28), **not seen** (no diff in this run).

| Id | Mechanism | Source | Decision |
|---|---|---|---|
| Q1 | A parameter without AS/REF/OUT/IN/PARAMS keeps ParamType 0 | XsParser.prg:2540-2555 (ParseParameterList) | allowlisted (7); the adapter writes As |
| Q2 | `LOCAL y IS Foo` gets LocalType As: ParseLocalVar never sets Is | XsParser ParseLocalVar | allowlisted (6) |
| Q3 | The last single-line class member of the file is extended to EOF, past END CLASS / END NAMESPACE | XsParser.prg:420-430 (`lastEntity:Kind:IsClassMember`, WithEnd(lasttoken)) | b-nx |
| Q4 | The last member of a class that another entity follows ends at the EOS after END CLASS: the next entity applies WithEnd(tokenBefore) to the last entity of the EntityList, across the END line | XsParser.prg:250-268 | b-nx |
| Q5 | A type without END (VOSTRUCT, UNION, VO class) is extended to the line before the next type or EOF | XsParser.prg:370-380, 410-419 (types loop) | not separately seen (VOSTRUCT/UNION are Unsupported) |
| Q6 | A pseudo-entity followed by a real entity ends at the last default-channel token before that entity (stop < start, or the first token of the file) | XsParser.prg:258-268 (walk back to the default channel) | allowlisted (9–29) |
| Q7 | CustomAttributes contains the preceding `///` doc comment text | XsParser Parse, attributes + doc trivia | not seen as its own class |
| Q8 | DO WHILE / DO CASE list their own WHILE / CASE token as the first child | XsParser ParseBlockStart | mirrored |
| Q9 | An attribute line without `;` before a member is a standalone Attribute entity | XsParser.prg:353-356 | mirrored |
| Q10 | Local span.start/stop are one more than the token offsets: `startIndex := xmember:Interval:Start+1` | SourceWalker.prg:107, applied :148 | allowlisted (0, 1) |
| Q11 | An entity closed by an enclosing END line ends at the token before its final EOS; followed by another entity it ends at the EOS | XsParser.prg:336-343, 250-268 | mirrored (R20); extended to END-line entities in this task |
| Q12 | The last FUNCTION with END FUNCTION is extended to EOF | XsParser.prg:432-434 | b-nx (with Q3) |
| Q13 | (1) several field declarators: the first ends before it starts; (2) nested BEGIN NAMESPACE keeps only the innermost name; (3) an entity before a standalone attribute keeps its header range | XsParser ParseClassVars; namespace assignment in the types loop :381-398 | (1) b-nx, (2) allowlisted (32), (3) with Q14(a) |
| Q14 | (a) A real entity followed by a pseudo-entity keeps its header range (ParsePPLine and USING add to the EntityList without WithEnd); (b) a pseudo-entity that is the last entity is extended to EOF; (c) block gaps: `FOR LOCAL i` gives no block, ENDFOR / END FOR do not close FOR | XsParser.prg:176-184 (ParsePPLine, ParseUsing), :432-434; FormattingRules | (a) allowlisted where the delta is -2 (30, 31), else b-nx; (b) allowlisted (9–29); (c) small Blocks classes |
| Q15 | `NEXT i`, `ENDIF x`, … are UDC_KEYWORD tokens after the standard header; block children get that type | XSharpDefs.xh `#command NEXT <*any*> => NEXT` | not mirrored; small Blocks classes |
| Q16 | ParseExpressionAsTokens counts `<` / `>` as brackets, so `LOCAL w := (a < b) AS LOGIC` and `IIF(c, a > 0, b < 0)` split or swallow the type | XsParser ParseExpressionAsTokens | small Locals classes (expression, typeName) |
| Q17 | ParseLocals prefixes the member source with each PP/attribute entity's SourceCode and the class header and subtracts one line per prefix; a multi-line prefix leaves the locals too far down | SourceWalker.prg:114-117, 125-128, 140 | allowlisted (2–5, delta 1 and 2); delta ≥ 3 b-nx |
| Q18 | ParseConstructor parses the calling convention but never assigns it, and does not apply the Clipper parameter rule | XsParser.prg:2065 (vs ParseSignature :2479-2484) | allowlisted (8) |
| Q19 | An entity followed by an entity with an XML doc comment ends at its last token, not at the EOS: tokenBefore stays LastToken because no trivia of the next entity lies before its doc comment line | XsParser.prg:173, 220-224 | allowlisted (30, 31, src/Runtime only); elsewhere b-nx |
| — | `Set(Set.Path, x)` starts a SET accessor block: ParseBlock starts a block for any line whose first keyword starts a formatting rule | XsParser.prg:1144-1158 | b-nx |

## Appendix C. Allowlisted classes with 10 or more diffs (final run)

| Area | Rule | Field | Kind | Allowlisted | Entries |
|---|---|---|---|---:|---|
| Locals | Value | span.start | Method | 11737 | 0 |
| Locals | Value | span.stop | Method | 11733 | 1 |
| Locals | Value | span.start | Function | 5204 | 0 |
| Locals | Value | span.stop | Function | 5202 | 1 |
| Entities | Value | parameters[*].paramKind | Method | 1533 | 7 |
| Locals | Value | span.startLine | Method | 1313 | 2, 4 |
| Locals | Value | span.endLine | Method | 1313 | 3, 5 |
| Entities | Value | parameters[*].paramKind | Constructor | 1249 | 7 |
| Locals | Value | span.stop | Access | 570 | 1 |
| Locals | Value | span.start | Access | 570 | 0 |
| Entities | Value | parameters[*].paramKind | Assign | 567 | 7 |
| Locals | Value | span.stop | Assign | 322 | 1 |
| Locals | Value | span.start | Assign | 322 | 0 |
| Locals | Value | span.stop | Constructor | 290 | 1 |
| Locals | Value | span.start | Constructor | 290 | 0 |
| Entities | Value | span.stop | Field | 225 | 30 |
| Entities | Value | span.endColumn | Field | 220 | 31 |
| Entities | Value | span.stop | Property | 205 | 30 |
| Locals | Value | localKind | Method | 203 | 6 |
| Entities | Value | parameters[*].paramKind | Function | 195 | 7 |
| Entities | Value | span.endColumn | Property | 193 | 31 |
| Entities | Value | span.endColumn | Method | 143 | 31 |
| Entities | Value | span.stop | Include | 140 | 9 |
| Entities | Value | span.endColumn | Include | 139 | 11 |
| Entities | Value | span.endLine | Include | 138 | 10 |
| Entities | Value | span.stop | Method | 134 | 30 |
| Entities | Value | callingConvention | Constructor | 113 | 8 |
| Locals | Value | span.start | Procedure | 111 | 0 |
| Locals | Value | span.stop | Procedure | 110 | 1 |
| Locals | Value | localKind | Function | 77 | 6 |
| Locals | Value | localKind | Access | 65 | 6 |
| Entities | Value | span.stop | Define | 50 | 12 |
| Entities | Value | span.endLine | Define | 50 | 13 |
| Entities | Value | span.endColumn | Define | 50 | 14 |
| Entities | Value | span.endColumn | Access | 39 | 31 |
| Entities | Value | span.stop | Access | 36 | 30 |
| Locals | Value | span.startLine | Access | 35 | 2 |
| Locals | Value | span.endLine | Access | 35 | 3 |
| Entities | Value | span.endColumn | Constructor | 32 | 31 |
| Entities | Value | span.stop | Constructor | 29 | 30 |
| Locals | Value | localKind | Assign | 26 | 6 |
| Locals | Value | span.startLine | Constructor | 25 | 2, 4 |
| Locals | Value | span.endLine | Constructor | 25 | 3, 5 |
| Entities | Value | span.stop | Command | 25 | 18 |
| Entities | Value | span.endColumn | Command | 25 | 20 |
| Locals | Value | span.startLine | Assign | 23 | 2 |
| Locals | Value | span.endLine | Assign | 23 | 3 |
| Entities | Value | span.endLine | Command | 21 | 19 |
| Entities | Value | span.stop | Function | 20 | 30 |
| Entities | Value | span.endColumn | Function | 20 | 31 |
| Entities | Value | span.endColumn | Assign | 18 | 31 |
| Entities | Value | span.stop | Assign | 17 | 30 |
| Entities | Value | span.stop | Translate | 15 | 24 |
| Entities | Value | span.endColumn | Translate | 15 | 26 |
| Entities | Value | parameters[*].paramKind | Procedure | 11 | 7 |

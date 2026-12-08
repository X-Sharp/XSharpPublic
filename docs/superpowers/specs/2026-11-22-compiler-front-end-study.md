# Compiler Front-End Study: Parsing the X# Compiler with the Roslyn-Style Parser

| | |
|---|---|
| **Status** | Study (investigation only); superseded in parts by the bridge prototype results, see section 11; section 9 re-evaluated in section 13 |
| **Date** | 2026-11-22 |
| **Base** | `feature/parser-phase1-diff` (local, not merged): the new parser serves the IDE only |
| **Question** | What would it take for the compiler to parse with `XSharp.Syntax` / `XsLanguageParser` instead of ANTLR (`XSharp.g4`, `XSharpParser`, the tree transformations)? |
| **Parent spec** | `2026-10-09-roslyn-style-parser-design.md` (Phase 3 "Compiler", estimated there at 12–18 PM) |
| **Weighting** | Balanced (user, 2026-11-22): build speed, one parser, ANTLR removal and diagnostics are all weighed; "not worth it" is an allowed answer |

## 0. Summary

- **Where the time goes.** Measured per stage on four corpora (section 4), warm process: the ANTLR parse is 35–70% of
  the compiler's front end (lex + preprocess + parse + transformation). The new parser reads the same preprocessed
  tokens **4.8–8.8x faster** than ANTLR and agrees with ANTLR's verdict (ok / syntax error) on all 55,784 measured files.
  But the front end is only part of a compile: a cold `xsc` run of `XSharp.Core` spends about 1 s of 6.6 s in the ANTLR
  parse (≈ 14%), and normal builds go through the shared compiler server (`/shared`), where ANTLR is already warm.
  **Expected build-time gain: roughly 5–15% per project, more on large VO code bases.** Speed alone does not justify a
  multi-month project.
- **The cheapest real path is a tree bridge, not a new lowering.** The new parser's tree can be converted into the
  ANTLR context objects (`XSharpParserRuleContext` subclasses with the original `XSharpToken`s) that the existing
  `XSharpParseErrorAnalysis` and `XSharpTreeTransformation*` already consume. Everything downstream (the ~18.5K lines of
  transformation, `MemberData`, `IXParseTree` positions, the ~25 binder/Roslyn files that test ANTLR context types,
  doc comments via `XTokens`) stays untouched, and correctness becomes **mechanically checkable per file**: the bridged
  tree must print the same as ANTLR's (`ToStringTree`). Estimate **75–130 person-days** (section 6), against
  250–380 for a new lowering (option A, the parent spec's Phase 3).
- **What the bridge does not give:** ANTLR does not disappear (the context classes and the runtime's tree types stay;
  only ANTLR's prediction and the parser's run time go), and a grammar change then touches three places (g4 for the
  context classes, the new parser, the bridge). Removing ANTLR completely needs option A on top.
- **The larger benefit is in the editor (section 10):** with the compiler on the new parser, the binder's semantics can
  reach the editor per X# token (exact references, rename, types, live compiler diagnostics, the base of a language
  server), and with a lowering that tolerates broken members even on half-written code. Most of it is reachable with A'.
- **The unknown that decides it:** the oracle compares verdicts only. How far the new parser's tree *shape* deviates
  from ANTLR's has never been measured (known: OI-050..053; Compiler-mode splits OI-040..046). A 2–3 week timeboxed
  bridge prototype with the tree-equality runner measures exactly that.
- **Recommendation (section 8):** not before the IDE branch is merged (OI-014, OI-216, OI-251; a release is in
  progress). Then a timeboxed bridge prototype as the go/no-go step. If ANTLR is to go for good, the route is A' first,
  then A construct by construct behind the same switch (section 9). Go to the bridge if tree differences are few and
  the X# developers value "one recognizer for IDE and compiler" plus a faster front end; stop if they are many. A new
  lowering (A) or a parser that builds C# directly (B) is not recommended.
- **Overtaken by the prototype (section 11, 2026-11-23):** the tree shape is measured and equal (G1 closed: every unit of
  every corpus identical, three deliberate readings allowlisted); the build-time gain measured larger than estimated here
  (`XSharp.Core` −14–15 %, a large VO base −25 % wall time); the prototype ran before the IDE branch merge, on a local
  branch, and went on through phase 4 (compiler switch).
- **Path to removing ANTLR re-evaluated (section 13, 2026-11-24):** a calibration spike lowered the control statements from
  the X# tree, byte-identical (`XSharp.Core` DLL and PDB, compiler suite), in well under an hour. Revised order: downstream
  contracts behind an interface first, a lowering driver over the X# tree, then families; the syntax-error policy (G3)
  gates both ANTLR removal and the editor benefits.
- **Second calibration (section 13.4, 2026-11-24):** VO binary and assignment expressions lowered from the X# tree on top of
  step 4a, byte-identical (`XSharp.Core`, suite, base A IL); no downstream break; the cost sits in the children's shapes and in
  `XNode` tests inside the transformation (OI-297).
- **Lowering driver (section 13.5, 2026-11-25):** bounded by the bridge, 17 % of the front end and 2–4 % of a base-A build; the
  speed is already in the bridge (base A −35 % build wall; on .NET 9 `XSharp.Core` −60 %). Not a speed lever; part of the end of step 3.

## 1. Architecture today

### 1.1 The compiler pipeline

`CSharpSyntaxTree.ParseText` dispatches `.prg` files to `XSharpLanguageParser.ParseCompilationUnitCore`
(`XSharpCodeAnalysis/Parser/XSharpLanguageParser.cs:139-445`). Roslyn parses the files of a compilation in parallel
(`RoslynParallel.For` in `CSharpCompiler.cs:71`), so the front end below runs once per file, on several cores.

```
source text
  → XSharpLexer (hand-written, ANTLR IToken / XSharpToken)            Parser/XSharpLexerCode.cs       2,886 lines
  → XSharpPreprocessor (token based: #define, #ifdef, #include,        Preprocessor/*.cs               8,181 lines
       UDC #command/#translate, #pragma, std header XSharpDefs.xh)
       skipped when NoStdDefs and the file has no PP tokens
  → XSharpParser (ANTLR 4.6.1, generated, SLL first, LL on failure)    XSharp.g4 1,532 lines, Generated/ 35.5K lines,
                                                                       Antlr4.Runtime/ ~40K lines
  → XSharpParseErrorAnalysis (listener, 87 overrides, 47 error codes)  1,147 lines
  → XSharpTreeTransformation{Core→RT→VO|XPP|Fox} (listener)            18,497 lines (Core 10,714, RT 4,803,
       builds "pseudo-C#" Roslyn green nodes, each with XNode = the     Fox 1,473, XPP 1,308, VO 199)
       ANTLR context or token it came from
  → modified Roslyn binder / lowering / emit (`#if XSHARP` in 249 Roslyn files)
```

On any syntax error the transformation is skipped and the compilation unit is empty except for the errors as skipped
trivia (`XSharpLanguageParser.cs:354-377`). The binder never sees a partial tree.

### 1.2 What the transformation depends on

| Coupling | Count | Notes |
|---|---:|---|
| Listener overrides (`Enter*`/`Exit*`) | 371 | Core 250, RT 54, Fox 43, XPP 19, VO 5 |
| Distinct ANTLR context types used | 247 (of 327 generated) | `XP.*Context` |
| `context.<field>` accesses | 2,462 | labeled children (`context.Expr`, `context._Args`, `context.w`, …) |
| `Put`/`Get<T>` (child result cache on the context) | ~1,020 | the C# node of each child is stored on the ANTLR node |
| `IToken`/`XSharpToken`, `.Start`/`.Stop` | ~40 / ~113 | sequence points, keyword tokens (`SyntaxKeyword()`) |
| Error codes reported by the transformation | 79 distinct | semantic checks done during lowering |

The transformation is a listener over ANTLR contexts through and through: an adapter that made `XsSyntaxNode`s look
like contexts would have to imitate 247 types and their labeled fields, which is the same work as building real
context objects (section 3, option A').

### 1.3 What downstream (binder, Roslyn) reads from the ANTLR tree

38 files outside the parser mention `XNode` / ANTLR context types (`IXParseTree`, `XSharpParserRuleContext`,
`XSharpToken`), about 25 of them real uses (the rest are `System.Xml.Linq.XNode` false positives in Roslyn), 253
references. The main contracts:

- **`IXParseTree`** on every green node's `XNode` (`Parser/XSharpParserCode.cs:1428`): `Position`, `FullWidth`,
  `SourceFileName`, `Line`, `Column`, `SourceSymbol` (the UDC anchor token) and `GetLocation`. All diagnostics, line
  mapping, sequence points and `#pragma warning` state go through it (`Syntax/CSharpSyntaxTree.cs`, 42 refs).
- **`IMemberContext.Data`** (`MemberData` flags: Clipper calling convention, memvars, PCount, …), set by the
  transformation, read by symbols and the binder (`XP.IMemberContext`, 19 refs).
- **Context type tests in semantics** (~100 refs): `BinaryExpressionContext` (VO `=` semantics), `AccessMemberContext`
  (`:` vs `.`), `PrimaryExpressionContext`, `CodeblockCodeContext`, `NamedArgumentContext`, `LiteralExpressionContext`,
  `VoCastExpressionContext`, … in `Binder_Operators` (23), `DiagnosticsPass` (21), `Binder_Invocation`,
  `Binder_Expressions`, `OverloadResolution`, `Conversions`, `LocalRewriter_*`, `Source*Symbol`.
- **Token streams on the compilation unit** (`XTokens`, `XPPTokens`): XML doc comments
  (`DocumentationCommentCompiler.IncludeElementExpander.cs`, 20 refs) and pragma handling.

### 1.4 Other ANTLR users

| User | What | ANTLR parser? |
|---|---|---|
| Fragment re-parses inside the compiler | interpolated-string holes (`XSharpTreeTransformationCore.cs:10649`, `parser.expression()`), attribute strings (`:4843`), preprocessor `#if` expressions (`XSharpPreprocessor.cs:2857`) | yes |
| Scripting / `xsi` | start rule `script` | yes |
| `XSFullMacroCompiler`, `XSVulcanMacroCompiler` | the full compiler with `MacroScript` (start rule `macroScript`) | yes |
| Debugger expression evaluator | `XSharpEvaluator/XSyntaxHelpers.cs:48`, `parser.expression()` | yes |
| `XSharp.VSParser.dll` | lexer + preprocessor + ANTLR parser for VS (`VSPARSER` build of the same sources) | yes |
| CodeDom provider (WinForms designer) | `VsParser.Parse` + `XSharpTreeDiscover*` listeners (~120 context refs) | yes (parent spec Phase 2) |
| Runtime macro compiler (`src/Runtime/MacroCompiler`) | own hand-written lexer/parser, forked preprocessor copy | no |
| IDE code model, colorization, FAR, inlay hints (this branch) | the new parser + native lexer | no |

So "the compiler parses with the new parser" and "ANTLR is gone" are two different goals: the second also needs the
fragments, scripting, the macro compilers, the evaluator, VSParser and CodeDom moved.

## 2. Where the new parser stands for compiler use

What exists (branch `feature/parser-phase1-diff`):

- `XsParseMode.Compiler` and `XsSyntaxTree.ParseTokens(tokens, options, Compiler, pragmaOptions)`
  (`XsSyntaxTree.cs:272`): parses the **compiler's own preprocessed token stream**. The compiler would not need the new
  parser's preprocessor or the native lexer: UDC, `#include`, `#ifdef`, `#line` stay exactly as today.
- Memvar statements decided with the preprocessor's `#pragma options`, as ANTLR's `HasMemVars` does.
- All dialects (Core, VO, Vulcan, Harbour, XPP, FoxPro incl. the main program OI-176).
- Oracle C1 (`XsOracle`, `XSharpSyntax.Diff`): per file, ANTLR and the new parser judge the same preprocessed stream;
  gate runs on the repo corpus (2,356 files) and the two external bases show 0 unallowlisted disagreements, and
  `oracle-allowlist.json` is empty. This study's harness confirms it: 0 disagreements on 55,784 files (section 4).
- Error recovery and a lossless tree for any input; nesting budget instead of stack overflows (OI-127, OI-159).

What the compiler needs and the new parser does not have:

| # | Gap | Size / note |
|---|---|---|
| G1 | **Tree-shape parity with ANTLR is unmeasured.** The oracle compares verdicts only, not shapes. Known deviations: OI-050 (query clause keyword as cast operand), OI-051 (alias with prefix operator, `!a == b`), OI-052 (`f(o:a < b, c > (d))` as generic call), OI-053 (WITH shapes not compared); known Compiler-mode splits without a corpus file: OI-040..046. The real count is unknown. | The decisive unknown; measurable with the bridge (section 5.2). |
| G2 | **Entry points**: only `ParseCompilationUnit` (+ Fox main program). Missing: `script`, `macroScript`, `expression` (interpolation holes, evaluator), attribute fragments, the `#if` expression. | ~10–15 PD; with the bridge the fragments can stay on ANTLR at first. |
| G3 | **Syntax-error diagnostics differ.** The new parser derives 7 codes (XS1003 "'x' expected", XS1073 unexpected token, XS9002 skipped entity, …); ANTLR reports XS9002 with ANTLR's "mismatched input … expecting {…}" text. Only the verdict agrees today, and the first-error position is reported but not gated. | A policy decision (section 5.4), not code. |
| G4 | **Positions** in a Compiler-mode tree are offsets into a synthesized text of the preprocessed tokens. The compiler needs source positions, include file names and UDC anchors. | Free with the bridge (the original `XSharpToken`s are kept by ordinal); option A must implement `IXParseTree` on new nodes. |
| G5 | **Post-parse checks** (`XSharpParseErrorAnalysis`, 47 codes) run on the ANTLR tree; only 2 of those codes exist in the new parser. | Free with the bridge; option A must port them (1.1K lines). |
| G6 | **Upstream hooks and merge prerequisites** of the branch itself: OI-216 (`SymPPIds` per dialect: changes compiler behaviour in multi-dialect processes such as the compiler server), OI-251 (preprocessor hook sign-off), OI-014 (rebase, push). | Must land first, independent of this study. |
| G7 | Native lexer for the compiler (optional): OI-241 (second copy of the lexer logic, parity gate), OI-252 (the compiler's preprocessor throws on a bare `#line`; decide its behaviour when the compiler moves). | Only relevant for option C1 / full ANTLR removal. |

Not gaps: codeblocks and macro expressions (`&`) are ordinary expressions for the parser; memvars/dynamic are decided
by the transformation and the binder; `#pragma options` / `#pragma warnings` are collected by the preprocessor, which
stays.

## 3. Options

### A. New lowering: `XsSyntaxNode` → pseudo-C# (the parent spec's Phase 3)

Write a new transformation from the X# tree to the same green nodes, port `XSharpParseErrorAnalysis`, implement
`IXParseTree` and `MemberData` on the new nodes, and replace the ~100 context type tests in the binder and Roslyn files
by tests on new node kinds or on flags. **Size:** rewrite of ~19.6K lines plus ~25 semantic files; parent spec estimate
12–18 PM (≈ 250–380 PD), which the transformation's coupling (section 1.2) gives no reason to lower. **Gain:** ANTLR
can then be removed from the compiler (after G2 and the other users of 1.4); one grammar. **Risk:** high: every special
case of the transformation (codeblocks, memvars, late binding, Fox arrays, XPP classes, sequence points) is
re-implemented; correctness is only checkable on the output (SaveAsCSharp dump, IL, PDB), not per construct; long
parallel maintenance of two lowerings while the language moves (R2 of the parent spec).

### A'. Tree bridge: `XsSyntaxNode` → ANTLR contexts (recommended candidate)

A bridge walks the new tree and builds the ANTLR parse tree the generated parser would have built: the
`XSharpParser.*Context` objects (public classes with public labeled fields, constructible without the parser), with
`XTerminalNodeImpl`s over the **original** `XSharpToken`s (Compiler-mode tokens map back by ordinal), parents, `Start` /
`Stop`, and the per-context data the grammar actions set. Then `XSharpParseErrorAnalysis` and
`XSharpTreeTransformation*` run unchanged.

- **What changes:** one new component (the bridge, one builder per node kind; 167 node kinds map onto 327 context
  classes, many-to-one per alternative), a compiler switch, a tree-equality runner. Nothing downstream changes.
- **Verification is per file and exact:** the bridged tree's `ToStringTree()` (rule names, alternatives, tokens) must
  equal ANTLR's tree for every file of a corpus. Equal trees imply identical transformation output, hence identical IL,
  PDB and diagnostics for valid code, by construction.
- **Gain:** ANTLR's prediction (the 35–70% of the front end in section 4) is replaced by the new parser plus a cheap
  conversion; one recognizer for IDE and compiler, so a grammar fix in the new parser shows in both; the compiler gets
  the new parser's recovery for syntax errors (section 5.4).
- **Cost that stays:** the generated context classes, the ANTLR runtime's tree types and `XSharp.g4` (as the schema of
  the contexts) remain. A grammar change touches the g4 (contexts), the new parser and the bridge — three places,
  until option A follows. ANTLR's parser itself stays for the fragments (G2) and as the fallback switch.
- **Risk:** medium; concentrated in G1 (tree-shape differences must be fixed in the new parser, usually towards
  ANTLR's reading, which can conflict with IDE-side choices) and in reproducing the contexts' side data exactly.

### B. New parser builds the C# tree directly

Fold the transformation into the parser (emit pseudo-C# while parsing). Rejected: it throws away the X# tree the IDE
needs (two parsers again), cannot run side by side with a per-construct comparison, and has all the costs of A plus a
harder-to-test structure.

### C. Keep ANTLR in the compiler; share pieces or speed it up

- **C1 Native lexer in the compiler** through the preprocessor hook (OI-251, `IPPLexerServices`): lexing is 8–16% of the
  warm front end (section 4); the native lexer is faster but the gain on a whole compile is a few percent. Needs OI-241
  and OI-252 settled. 10–20 PD. Low value alone.
- **C2 Make ANTLR cheaper:** the SLL→LL fallback re-parses whole files (3–47 files per corpus here); cold DFA warm-up is
  large in a fresh process (section 4.2). Normal builds already avoid the cold cost through the compiler server. Small,
  uncertain gains; not studied further.
- **C3 Status quo:** the compiler keeps ANTLR; the new parser stays the IDE parser, held in step by the oracle and the
  parity gates. Cost: the drift risk R2 (every grammar change in two parsers), which exists today anyway.

## 4. Measurements

### 4.1 Front-end stages per corpus (warm process)

Harness (scratch, not in the repo): per file, single thread, .NET 9, Release build of this branch, pinned to the P-cores
(mask 0xFFFF, above-normal priority): `XSharpLexer` + token fill (*lex*), `XSharpPreprocessor` (*pp*; skipped as the
compiler does when `NoStdDefs` and no PP tokens), ANTLR parse as the compiler runs it (SLL, LL after
`ParseCanceledException`) (*ANTLR*), `XsSyntaxTree.ParseTokens` in Compiler mode on the same preprocessed tokens
(*new*; `GetParseDiagnostics` adds ≤ 25 ms per corpus), and the compiler's whole `XSharpSyntaxTree.ParseText`
(lex + pp + ANTLR + error analysis + transformation, *full*). *Transformation* = full − (lex + pp + ANTLR), a difference
of separate timings, so approximate. Median of 3 passes after one warm-up pass (base B: 1 pass after warm-up).

| Corpus | Files | Lines | lex | pp | ANTLR | new | full | transformation (≈) | ANTLR / new | ANTLR share of full |
|---|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|
| Runtime Core (XSharp.Core, .Rdd, .SQLRdd) | 216 | 75,433 | 147 | 851 | 623 | 131 | 1,763 | 142 | 4.8x | 35% |
| VOSDK (Vulcan) | 248 | 146,520 | 158 | 899 | 1,433 | 162 | 2,864 | 374 | 8.8x | 50% |
| External base A (VO, NoStdDefs) | 8,416 | 1,654,793 | 4,325 | 1,208 | 17,524 | 2,955 | 26,506 | 3,449 | 5.9x | 66% |
| External base B (VO, NoStdDefs) | 46,904 | 7,377,096 | 18,294 | 4,385 | 96,498 | 15,896 | 137,902 | 18,725 | 6.1x | 70% |

(ms per corpus pass.) Verdicts: ANTLR and the new parser agree on all 55,784 files (1 syntax error in VOSDK, found by
both); 0 crashes; SLL→LL fallbacks 4 / 3 / 15 / 47.

Readings:

- With the standard header (repo corpora) the preprocessor dominates; on the external bases (NoStdDefs) the ANTLR parse
  does: two thirds of the front end.
- Replacing ANTLR by the new parser plus a bridge (estimated at ≤ the new parser's own time) would cut the warm front end
  by roughly 25–30% on the repo corpora and **about 50%** on the external bases (base A: 26.5 s → about 12–13 s).
- The transformation itself is cheap (10–14% of the front end); rewriting it (option A) buys no speed.

### 4.2 Cold process and a real compile

- **First pass (cold process):** ANTLR took 11.8 s / 9.5 s / 51.8 s / 177.8 s on the four corpora against 0.62 / 1.43 /
  17.5 / 96.5 s warm; the new parser 0.24 / 0.25 / 2.7 / 14.8 s cold. ANTLR's adaptive prediction builds its DFA
  cache at run time; on .NET 9 the first pass also pays tier-0 JIT of the huge generated methods. This cost is per
  process.
- **A cold `xsc` (net472, Release build of this branch) on `XSharp.Core`** (71 files, 22,816 lines, exact project
  options, `/deterministic`, 3 runs): full compile **6.6 s**, `/parseonly` (lex + pp + ANTLR, no transformation, no
  binding) 2.55 s, `/lexonly` 1.6 s. The ANTLR parse is ≈ 0.95 s, **≈ 14% of the cold compile**; the projected saving
  with the new parser ≈ 0.8 s (≈ 12%).
- **Real builds use the compiler server:** the installed X# MSBuild task runs `xsc.exe /shared` (`UseSharedCompilation`
  true in the binlog), so ANTLR's DFA stays warm across projects. The same project built through MSBuild took 1.58 s for
  the first target framework and **0.62 s** for the second (warm server, installed X# 3.x). In that warm compile the
  front end's parse share is again ~one quarter to one third of the CPU time, spread over cores.
- **Conclusion on speed:** per project 5–15% of build time, the upper end for large VO code bases with long method
  bodies, the lower end for header-heavy projects. Noticeable on big solutions, not transformative.

## 5. Verification strategy

### 5.1 Switch

A hidden compiler option (e.g. `/parser:antlr|xs`, default `antlr`) selects the recognizer in
`XSharpLanguageParser.ParseCompilationUnitCore`; with `xs` the bridge produces the tree, everything else is unchanged.
An environment variable override lets whole solution builds and CI run either way without project changes. The
fallback `xs → antlr` for a file whose bridge reports an internal error keeps users safe during the opt-in release.

### 5.2 Gates, cheapest first

1. **Oracle C1** (exists): verdict agreement on repo, fixtures and both external bases — 0 today.
2. **Tree equality (new, the main gate):** per file, `ToStringTree()` of the bridged tree equals ANTLR's, plus a field
   check of the labeled children and the token identity; runs in the `XSharpSyntax.Diff` runner next to the oracle
   (same corpora, same allowlist mechanism, every entry with a reason). Target 0 differences on valid files.
3. **Compiler test suite twice:** `RunCompilertests.cmd` with `antlr` and with `xs` (1,029 fixed and 120 "MUST REPORT
   ERROR" tests in the Phase 0 run; the broken ones are judged by the exit code, expected warnings by code, file and
   line): `LogFixed.Log` / `LogBroken.Log` identical except the accepted syntax-error texts (5.4).
4. **Byte-identical output:** build the runtime (`Runtime.slnx`), VOSDK and both external bases with each switch and
   compare the output assemblies and PDBs byte by byte (the projects use `/deterministic+`). Equal bytes are the
   strongest end-to-end check and cost only build time (base B takes the longest).
5. **Runtime tests** (`XSharp.Core.Tests`, `XSharp.RT.Tests`, VFP/XPP tests) on the `xs`-built runtime.
6. **Debugger sanity:** sequence points are equal by construction (gate 4 compares PDBs); one manual stepping check.

### 5.3 Duration

Gates 1–4 in CI on every change of the parser or the bridge (gate 4 for the repo only; external bases locally before a
release). One release with `xs` as an opt-in, one with `xs` as default and `antlr` as fallback, then decide whether to
remove the fallback.

### 5.4 Syntax errors

For invalid code byte-identical diagnostics are not achievable: ANTLR's messages contain its expected-token sets. Two
policies: (a) keep running ANTLR in LL mode for a file the new parser rejects, to report ANTLR's errors exactly (costs
nothing on valid code; the fallback path exists anyway), or (b) report the new parser's diagnostics (clearer, recovery
gives more than the first error; changes the text of every syntax error message users see). Recommendation: (a) for the
opt-in release, (b) as a separate, announced decision of the X# developers. Either way the post-parse checks
(`XSharpParseErrorAnalysis`, 47 codes) and the transformation's 79 codes stay identical with the bridge.

## 6. Effort (rough person-days)

### 6.1 Option A' (bridge)

| Phase | Content | PD |
|---|---|---:|
| 0 | Prerequisites: IDE branch merged (OI-014, OI-216, OI-251) | outside this estimate |
| 1 | **Prototype (go/no-go):** bridge for statements, expressions and the common entities in Core/VO, tree-equality runner in `XSharpSyntax.Diff`, first numbers on all corpora | 10–15 |
| 2 | Bridge complete: all node kinds and dialect forms (XPP, FoxPro, Harbour, VO declares, UDC-expanded shapes), context side data (`Start`/`Stop`, parents, grammar action data) | 20–35 |
| 3 | Fix tree-shape differences in the new parser until gate 2 is 0 on all corpora (OI-040..053 and whatever phase 1 finds; must not regress the IDE gates) | 15–40 |
| 4 | Compiler switch, file-level fallback, syntax-error policy 5.4 (a) | 8–12 |
| 5 | Verification build-out: compiler tests twice in CI, byte compare of runtime and external bases, runtime tests | 10–15 |
| 6 | Opt-in release, bug fixing from the field | 10–15 |
| | **Total** | **75–130** (≈ 4–6 PM) |

Optional later: entry points for fragments, scripting, macro compilers and the evaluator (G2) 10–15 PD; native lexer in
the compiler (C1) 10–20 PD.

### 6.2 Option A (new lowering), for comparison

Parent spec Phase 3: 12–18 PM ≈ 250–380 PD, plus Phase 4 cleanup (2–3 PM) and the other ANTLR users of section 1.4 (VSParser,
CodeDom = parent spec Phase 2, 1–2 PM) if ANTLR is to be removed. A' is not lost work for A: its tree-equality gate and
the shape fixes are prerequisites A needs too, and A can then be done file by file behind the same switch.

## 7. Risks

| # | Risk | Impact | Mitigation |
|---|---|---|---|
| S1 | Many tree-shape differences (G1), some where the IDE wants a different reading than ANTLR | Phase 3 grows, or the bridge needs local re-parses | Measured in the prototype before committing; a node can carry the ANTLR reading for the bridge while the IDE uses its own view |
| S2 | Hidden side data on contexts (grammar actions, parser state read by the transformation) | Subtle output differences | Gate 2 checks fields, gate 4 compares bytes |
| S3 | Three places per grammar change (g4, parser, bridge) | Slower language work, drift | PR checklist; the oracle and gate 2 fail on drift; plan A later if this hurts |
| S4 | Syntax-error message changes (if policy 5.4 b) | User-visible, docs/tests depend on texts | Policy (a) first |
| S5 | Small team, release cadence; the IDE branch is not merged yet | Stalls half-way | Phase 1 is a timeboxed prototype with its own go/no-go; nothing ships until gate 2 is 0 |
| S6 | Gains smaller than expected on real builds (server keeps ANTLR warm, parallel parsing hides front-end time) | Effort not paid back by speed | Do not justify the project by speed alone (section 8) |

## 8. Recommendation

1. **Not now.** First merge the IDE branch (the parser, its hooks OI-216/OI-251, the CI step). The release in
   progress comes first.
2. **Then a timeboxed prototype of A' (10–15 PD)** with the tree-equality runner. Its output is the one number this study
   cannot give: how many files' trees differ from ANTLR's, and how hard the differences are.
3. **Go to A' if** the differences are few and fixable without hurting the IDE, and the X# developers want one recognizer
   for IDE and compiler (a fix in one place reaches both, the oracle becomes a tree-equality guarantee), a ~50% faster
   front end on large VO code bases and the new parser's recovery — and above all if they want the compiler's semantics
   in the editor or a language server (section 10). **Stop (C3) if** the differences are many or need
   IDE-hostile readings: then the new parser stays the IDE parser, kept in step by the oracle, and nothing is lost.
4. **Do not start A or B.** A new lowering costs 3x the bridge for no extra speed and no extra correctness; its only
   additional gain is removing ANTLR, which also needs VSParser, CodeDom, scripting, the macro compilers and the evaluator
   moved. Revisit A only when removing ANTLR is a goal on its own, and then on top of A' (section 9).
5. **What it gains, honestly:** build time −5…15% per project (more on big VO bases); one parser for IDE and compiler
   (the main structural gain); better syntax-error recovery in the compiler (limited value: the compiler skips the
   transformation of any file with a syntax error, so recovery only improves the syntax diagnostics); the base for
   binder-exact editor features and a language server (section 10). **What it does not gain:** ANTLR removal, or faster binding/emit,
   which dominate a compile.

**Status of this recommendation (section 11):** step 2 is done and decided go, and phases 2–4 of section 6.1 followed on the
same local branch; the gain of step 5 measured larger (−14–15 % on `XSharp.Core`, −25 % wall time on a large VO base). Step 1
still holds for the merge: nothing is merged before the IDE branch and the X# developers' go.

## 9. Path to removing ANTLR

If removing ANTLR is a goal on its own, the end state is option A (a lowering from the X# tree). The recommended route
there is **A' first, then A step by step behind the same compiler switch**, not A in one piece: a direct A rewrites the
18.5K-line transformation with correctness checkable only at the very end (IL, C# dump) and two complete lowerings in
parallel while the language moves — the largest risk of the parent spec.

| Step | Content | ANTLR afterwards | Rough effort |
|---|---|---|---|
| 1 | **A' (bridge)** as in sections 3 and 6. Produces the tree-equality gate: the X# tree provably encodes ANTLR's reading. A needs this gate anyway; without it a difference cannot be attributed to the parser or the lowering. | ANTLR's parser no longer runs for whole files (only fragments and the fallback switch). | 4–6 PM |
| 2 | **Freeze the generated parser.** Keep the context classes (generated once, then maintained by hand or by a small generator) and drop the ATN and prediction code; the g4 and the Java/ANTLR tool leave the build. | Grammar, generator and prediction engine gone from the compiler path; context classes remain as plain types. | small, once fragments (step 5) or the fallback no longer need the ANTLR parser |
| 3 | **Lower construct by construct (A).** Expressions, then statements, then entities, then dialect forms: each `Exit*` method reads the X# node instead of the context. After every step, byte-identical output against the `antlr` switch (compiler tests, runtime, external bases). The bridge needs fewer context types after every step. | Contexts shrink step by step. | 10–15 PM |
| 4 | **Free the downstream contracts:** `IXParseTree` and `MemberData` on the new nodes; the ~100 context type tests in the binder and Roslyn files (section 1.3) become tests on node kinds or flags; port `XSharpParseErrorAnalysis`. | No context type left in semantics. | part of step 3 |
| 5 | **Move the other ANTLR users** (section 1.4): entry points for expression and script (interpolated strings, attribute strings, `#if` expressions, scripting/xsi, the macro compilers, the debugger evaluator), CodeDom (parent spec Phase 2), the parser part of `XSharp.VSParser`. | ANTLR parser unused everywhere. | 2–3 PM |
| 6 | **Remove** the grammar, the generated code, the bridge and the `antlr` switch (after one release with `xs` as default). | Gone, except the token core below. | small |

**One limit to "ANTLR gone":** the lexer and the preprocessor are built on ANTLR types too (`IToken`, `XSharpToken :
CommonToken`, token streams, `ListTokenSource`). Leaving the ANTLR runtime completely needs either the native lexer and
the preprocessor hook in the compiler as well (OI-251, OI-241, OI-252), or keeping these few token and stream types as
own, slim types. The runtime is bundled as source (~40K lines), so the realistic outcome is the second: what one wants
to lose (grammar, generator, prediction, the parse-tree and listener infrastructure) goes; a small token core stays.

**Overall:** about 2–3 person-years for everything, the order of magnitude of the parent spec. The difference is that
every step ends in a releasable, verified state (byte-identical output behind the switch), so the work can stop after
any step without losing what was done: after step 1 the compiler already uses the new recognizer, after step 2 the
ANTLR tool chain is out of the build.

## 10. Benefits for the language service and a language server

### 10.1 Compiler-side benefits (for reference)

One grammar instead of two (today every language change goes into `XSharp.g4`, the ANTLR lexer and the new parser, and
the oracle only guards verdicts); about 75K lines less (ANTLR runtime ~40K, generated code ~35K) and no Java/ANTLR tool
in the build (after section 9 step 2); a recursive-descent parser that can be stepped through instead of SLL/LL
prediction quirks (e.g. OI-060, `STEP -1` read as a cast); a diagnostic instead of a stack overflow on deep nesting;
several clear syntax errors per file; build time −5…15% per project (section 4).

### 10.2 The VS language service

Today the semantic editor features (completion, Go To Definition, Find All References, rename, Quick Info, inlay hints)
run on the code model (`XSharpCodeModelXs`, its database and its own type resolution), not on the compiler's binder.
That is where their imprecision comes from (FAR candidate scans, overload filters, the late-bound option). With the
compiler on the new parser:

1. **Exact semantics per X# token:** X# token → pseudo-C# node → `SemanticModel.GetSymbolInfo`. This gives binder-exact
   references and rename (overloads, overrides, constructors), exact definitions, binder types for Quick Info and inlay
   hints, and semantic colorization (field, local, parameter, type). **Already reachable with A'**: the bridge builds
   every context from an X# node and can keep it there, so `XNode` leads from a C# node to its X# node; A gives the same
   map natively.
2. **Compiler diagnostics live in the editor** (the same XSnnnn as the build, without building): on a change only the
   edited file goes through the front end again (Roslyn replaces one syntax tree and binds lazily). The front end being
   about twice as fast on large VO files (section 4.1) matters here.
3. **Semantics despite syntax errors — the most important point.** Today a file with one syntax error becomes an empty
   compilation unit in the compiler (section 1.1); while typing the code is almost always briefly broken, so the whole
   file would lose all semantics. The new parser always yields a complete tree with recovery. For the binder to profit,
   the lowering must skip the broken parts: option A, or A' with a member-wise mode (broken members replaced by
   placeholders, the rest transformed as usual).
4. **Less own type resolution in the code model:** the database stays for fast overviews (navigation bar, class view,
   solution-wide search); resolving expressions moves to the binder.

### 10.3 A language server (LSP)

A language server for VS Code, Rider, Neovim and others needs parsing and semantics outside Visual Studio. Today's code
model is partly VS-bound and has its own semantics. After the move everything lives in `XSharp.CodeAnalysis`
(netstandard2.0 / net9), cross-platform:

| LSP feature | Source |
|---|---|
| Folding, document symbols, outline, syntactic semantic tokens | the new parser in IDE mode, incremental (exists) |
| Diagnostics | compiler front end + binder on the editor buffer |
| Hover, definition, references, rename, signature help, completion | the compiler's `SemanticModel` through the token map |

One parser for both modes keeps positions consistent, and the VS language service and a language server could share one
engine instead of being built twice.

### 10.4 Limits

- Names that exist only after UDC expansion have no unique source location and cannot be renamed safely.
- Late-bound calls on `USUAL` and macro (`&`) expressions have no static symbol; heuristics stay there.
- Two tree shapes: the compiler parses preprocessed text, the IDE raw text. The semantic side goes through the
  preprocessor and Compiler mode on every change — fast, but without the syntax side's incremental subtree reuse.
- Holding a large solution bound in memory (base B: 46,904 files) needs a workspace model with lazy binding like
  Roslyn's — a project of its own.
- For a language server the largest hurdle is the project system outside VS (references, dialect and compiler options
  from `.xsproj`), not the parser.

### 10.5 Effect on the recommendation

The strongest argument for A' → A is neither removing ANTLR nor build time, but **bringing the compiler's semantics into
the editor**: exact instead of heuristic, also on half-written code, and as the base of a language server. Most of it is
reachable with A' (token map, fast front end); "semantics despite syntax errors" needs a lowering that tolerates broken
members in addition. If the X# developers want these editor features, this raises the value of the bridge prototype
(section 8, step 2) and argues for continuing to at least A' plus a member-wise lowering.

## 11. Outcome (bridge prototype, phases 1–4)

Added 2026-11-23. Source: `2026-11-22-compiler-bridge-prototype-report.md` (sections 0–13) and the phase specs next to it;
branch `hpetriffer/compiler-bridge-prototype`, local, not pushed. The sections above stay as the record of the study.

**What was built.** The bridge (`XsSyntaxNode` → the ANTLR contexts of `XSharpParser`, option A') and a strict
tree-equality runner (context class, children, token identity, `Start`/`Stop`, parents, every labeled field; a self test
finds all planted mutations). Phase 1 measured, phase 3 fixed the differences in the new parser, phase 2 completed the
bridge (all node kinds, FoxPro, XBase++, Harbour), phase 4 put it into the compiler. The bridge now lives in
`XSharp.CodeAnalysis` and walks the green tree.

**Tree shape (G1, the study's decisive unknown).** Phase 1 found 16 different units in about 824,000, in five classes,
all explained. Three were fixed in the new parser (alias expressions, a generic member in an initializer, date literals);
two ANTLR readings that turn sensible code into compile errors were kept as the new parser reads them, by the user's
decision, with three fixture units allowlisted and an upstream item (OI-284). Gate 2 (`Bench --bridge-trees --gate`) now
passes on the repo (73,128 units), the fixtures (553) and both external bases (81,488 and 671,060 units): every unit
bridged, every bridged unit identical to ANTLR's tree.

**The switch (section 5.1).** `/parser:antlr|xs|xs-verify`, the environment variable `XSHARP_PARSER`, and the MSBuild
property `XSharpParser` that the build task passes as `/parser:` (OI-285; the compiler server reads the variable only at
its start). Default `antlr`, under which no new code runs. `xs` falls back to ANTLR per file on any diagnostic of the new
parser, a token mismatch, a construct the bridge cannot build, or an exception, so syntax errors keep ANTLR's messages
(policy 5.4 (a)). `xs-verify` parses with both and reports any tree difference.

**Verification (section 5.2).**

| Gate | Result |
|---|---|
| Compiler test suite, all three modes | `LogFixed.Log` and `LogBroken.Log` identical; `xs-verify` reports no difference and no fallback |
| `XSharp.Core`, `/deterministic` | byte-identical assemblies with ANTLR and with the new parser |
| Whole runtime (`Runtime.slnx`) | the same 98 diagnostics; all assemblies with identical IL. The solution build itself is not reproducible between two ANTLR runs (OI-286), so assemblies are compared by IL |
| Both external VO bases compiled whole | 31 and 97 X# compiles, no errors, the same warnings, identical IL in all assemblies but one, which differs between two ANTLR runs as well (a pre-existing compiler bug, OI-287); `xs-verify` silent |

**Speed (sections 0, 4.2, 8 step 5).**

| Measurement | ANTLR | New parser + bridge | Change |
|---|---:|---:|---:|
| Parse step (green parse + bridge vs ANTLR, repo / base A, warm, single thread) | 1 | 0.50 / 0.54 | 1.9–2.0x faster |
| `XSharp.Core`, cold `xsc` (5 alternating runs) | 4.18 s | 3.57 s | −15 % |
| `XSharp.Core`, compiler server (7 alternating runs) | 0.80 s | 0.69 s | −14 % |
| Large VO base (123 projects, 97 X# compiles), Rebuild, 2 alternating pairs | 980 s wall | 738 s wall | **−25 %** |
| Same, summed compiler time | 3,878 s | 2,117 s | **−45 %** |

The bridge's own cost sits at the floor: creating ANTLR's context objects alone costs 1.7–1.9 times the new parse, and
the green-tree bridge costs about that. The study's premise "bridge ≤ new parse" (section 4) therefore cannot hold with
the generated context classes; the speed gain comes anyway because ANTLR's parse is so much slower. The 5–15 % estimate of
sections 0 and 4.2 was conservative: on parse-heavy VO code the build gain measured −25 % wall time. The machine was
noisy (see section 12), so these are alternating pairs, not absolute values.

**Effort against section 6.1.** Phases 1–4 were estimated at 53–102 PD (75–130 PD with phases 5–6). They were done in
about one and a half calendar days (first commit 2026-11-22 14:52, results 2026-11-23 midday; 25 commits), agent-driven
with the user deciding at each checkpoint. Phase 5 is partly done (byte and IL compares of the runtime and both external
bases); its CI part is not. The numbers are not person-days and do not transfer to a manual estimate, but the bridge
proved far more mechanical than section 6.1 assumed once the cursor model was in place (report section 6).

**Open.**

- **Merge only after the X# developers' go** (user, 2026-11-22); before that the IDE branch itself (OI-014, OI-216,
  OI-251), on which the bridge branch is based.
- Phase 5 in CI (compiler tests in both modes) and phase 6 (opt-in release, default stays `antlr` until then).
- OI-283: lighter ANTLR context objects — measured 2026-11-23 and dropped: the label lists were miscounted (they include
  every context's `children` list) and lazy ones save 13–29 MB per pass and no measurable time, neither in the bridge nor in
  ANTLR's parse nor in a whole `XSharp.Core` compile. What remains is the contexts and their `children` lists, a change to
  the bundled ANTLR runtime (OI-288).
- OI-284: upstream issue for the two ANTLR readings kept differently.
- OI-286: the runtime solution build is not reproducible between runs.
- OI-287: wrong `[CallerLineNumber]` for calls without arguments (also in X# 3.1, independent of the parser); fix with
  test C992 on its own local branch `hpetriffer/callerline-empty-args`.
- Not covered by the bridge yet: the fragment parses (interpolated strings, attribute strings, `#if` expressions),
  scripting and the macro compilers (G2); they keep ANTLR.

## 12. Method notes

- Coupling counts: ripgrep over this branch (`XSharpCodeAnalysis`, `src/Roslyn`), patterns in the tables; Roslyn hits
  for `XNode` include `System.Xml.Linq` false positives, so "~25 real files" is a manual reading of the list.
- Stage harness: a scratch console project outside the repo (signed with the repo key under the bench's assembly name to
  reach the internals), referencing the Release `XSharp.CodeAnalysis.dll` and `XSharp.Syntax.Ide.dll` of this branch.
  Files are read with the default encoding; the external bases are read only, nothing was written there.
- `xsc` runs: the Release `xsc.exe` (net472) of this branch, response file built from the `Xsc` task parameters of a
  binlog of `XSharp.Core.xsproj` (net47), without `/shared` (in process, cold); output to the scratch directory.
- Machine: i7-12700 (8 P-cores + 4 E-cores), Windows 11; timings noisy at ±10–20% between passes, so ratios and shares
  are what this study relies on, not absolute values.

## 13. Path to removing ANTLR, re-evaluated (2026-11-24)

Section 9 was written before the bridge existed. This section re-evaluates its steps with what the prototype (section 11)
and a calibration spike for step 3 showed. Section 9 stays as the record.

### 13.1 Calibration spike: one construct family lowered from the X# tree

**What.** The control statements (`IF`/`ELSEIF`/`ELSE`, `DO CASE`, `DO WHILE`, `REPEAT`, `FOR`, `FOREACH`) of
`XSharpTreeTransformationCore` and their seven checks in `XSharpParseErrorAnalysis`, about 460 lines of old code or 2.3 %
of the 18.5K-line transformation, rewritten in the end-state form of option A: each method reads its structure (tokens,
optional parts, the form) from the X# node, and the C# node's `XNode` is a lowering object for that X# node instead of the
ANTLR context. Children (expressions, statement blocks) are still lowered by the old code; their results are reached
through a map from the child X# node to its context. Behind `/parser:xs`; `antlr` runs the old code. Throw-away code, kept
as a patch outside the repo.

**Result.** With `/parser:xs`:

| Check | Result |
|---|---|
| `XSharp.Core`, `/deterministic` | DLL and PDB byte-identical to `/parser:antlr` (sequence points included) |
| Compiler test suite | `LogBroken.Log` identical; `LogFixed.Log` identical after normalising the memory addresses some runtime tests print (7,640 lines); the same two runtime failures (C914, C955) in both modes |
| Not run | the runtime solution and the external bases |

**Effort.** About 25 minutes from the first edit to the verified state (one agent session; the reading before it took
about as long again), in three loops: build, `XSharp.Core` byte compare, suite. The conversion itself needed no
correction: every failure came from code outside the family (13.2, F4), and it was a crash, not a silent difference.

### 13.2 Findings

- **F1 The per-construct work is mechanical.** The C# construction stays line for line; only the source of tokens and parts
  changes. This is the property that made the bridge cheap (report §6), and it holds for the lowering too.
- **F2 A per-node side object is needed anyway, but one generic type is enough.** The lowering stores the C# result, the
  sequence point, start overrides (`ExitCondBlock` moves `Start` to the `IF`/`CASE` keyword) and positions on the node it
  lowers. One class implementing `IXParseTree` over an X# node (174 lines) covered the family. So the generated context
  classes need not survive as plain types (section 9 step 2); they can be replaced by one generic side object family by
  family.
- **F3 Every shape difference between the trees becomes lowering logic.** In this family: the first `IF` block has no X#
  node of its own (the IF statement holds its parts); the X# `FOR` has no node for ANTLR's assignment `i := 1` (the spike
  borrowed the assignment's lowering from the bridged context; a real lowering calls it with the parts); the sequence point
  of a statement that ends at an EOS takes the last token of the context's last non-EOS child (`AdjustLastToken`), a rule
  of ANTLR's child order. The bridge (6.6K lines) is the catalogue of these differences: each of its special cases has a
  counterpart in the lowering. Expressions have the most.
- **F4 Downstream reads `XNode` as an ANTLR context.** 70 places cast it to `XSharpParserRuleContext` or a context type,
  besides the ~100 context-type tests of section 1.3, and some walk `Parent` (the sequence-point mapping in
  `CSharpSyntaxTree.GetXNodeSpan` moves to the parent context for some node kinds). The family reached two of them: the
  sequence-point mapping and the `#pragma options` line lookup (`XSharpCompilationOptions.CheckOption`). Both can be
  written against an interface (start and stop token, parent, a node kind) that contexts implement too, without changing
  the output under `antlr`.
- **F5 No speed gain during the transition.** The converted family's contexts are still built: the bridge builds the whole
  tree, and the listener walk over the contexts drives both the transformation and the error analysis. The bridge's cost
  (about twice the new parse, section 11) goes only when the walk itself moves to the X# tree. A lowering driver that walks
  the X# tree and builds contexts only for subtrees not converted yet (an "inverted bridge") would let every converted
  family save its share at once.
- **F6 Syntax errors stay with ANTLR until G3 is decided.** Step 3 only sees files without syntax errors, because `xs`
  falls back to ANTLR on any diagnostic of the new parser (policy 5.4 (a)). Removing ANTLR, and the member-wise lowering of
  half-written code for the editor (section 10.2 point 3), both need the new parser's own syntax diagnostics in the
  compiler (policy 5.4 (b)): a decision for the X# developers, not code.

### 13.3 The steps, revised

| Step | Content | Change against section 9 |
|---|---|---|
| 1 | A' (bridge) | done (section 11) |
| 4a | **Downstream contracts behind an interface:** start/stop token, parent and node kind on `IXParseTree`; the 70 casts and ~100 context-type tests move to it; contexts implement it | moved first: output unchanged under `antlr`, checkable byte for byte, mergeable on its own, and it takes the downstream work out of every later family (F4). **Done 2026-11-24** as named facts (`IXNodeFacts`, design `2026-11-24-xnode-facts-design.md`, local branch `hpetriffer/xnode-facts`): the 103 catalogued sites ask facts, no downstream file names a context type (`docs/superpowers/tools/check-xnode-facts.py` reports 0), output byte-identical (OI-289) |
| 3' | **Lowering driver over the X# tree**, contexts only for subtrees not converted yet | new: brings the speed gain step by step instead of at the end (F5); to be designed before step 3 |
| 3 | **Families one by one** (statements, entities, expressions, dialect forms), each byte-identical against `antlr` (`XSharp.Core`, suite, runtime, external bases); a family's bridge cases go with it | as before; the spike calibrates the easy end (13.1) |
| G3 | New parser's syntax diagnostics in the compiler, no ANTLR fallback | named as a step: needed for ANTLR removal and the editor (F6) |
| 5 | The other ANTLR users (fragments, scripting, macro compilers, evaluator, VSParser, CodeDom) | unchanged |
| 2+6 | Grammar, generator, prediction, generated contexts, bridge and the `antlr` switch removed; a small token core stays | merged: once the contexts are gone (F2) there is nothing left to freeze |

**Effort.** The family took well under an hour of agent time for 2.3 % of the transformation, verified. Linear
extrapolation would give a few days for the whole transformation; the real figure is higher, because the calibrated family
is the easy end: expressions carry most of the binder coupling (F4) and of the shape differences (F3), the dialect code
overrides Core methods in chains (RT, VO, XPP, FoxPro), entities set `MemberData`, and every family needs the full
verification (the runtime and the external bases add about 15–20 minutes per run). The order of magnitude is weeks of
agent-driven work with checkpoints, against 10–15 person-months for step 3 in section 9. As in section 11 these are not
person-days and do not transfer to a manual estimate. Before committing to step 3, a second calibration on the hardest
family (VO binary and assignment expressions with their binder tests) would bound the upper end.

**Recommendation.** The merge policy stands (section 11: nothing before the X# developers' go, the IDE branch first). If
the work goes on towards ANTLR removal, the next steps are 4a (behaviour-neutral, the precondition of every family) and
the second calibration; 3' should be decided before families are converted in numbers, and G3 belongs in the case for the
X# developers, as it gates both ANTLR removal and the editor benefits of section 10.

### 13.4 Second calibration: VO binary and assignment expressions (2026-11-24, after step 4a)

**What.** The binary and assignment expressions of `XSharpTreeTransformationCore` and of the RT override (VO, Vulcan and the
other runtime dialects), about 265 lines of old code including the 139-line RT assignment with its memvar, macro and
aliased-field forms, lowered from the X# tree as in 13.1. This time the side object implements `IXNodeFacts` (step 4a): a fact
this family did not answer threw, so a run shows every fact downstream asks for these nodes. Throw-away code, kept as a patch
outside the repo.

**Result.** With `/parser:xs`: `XSharp.Core` DLL and PDB byte-identical; compiler test suite identical in both modes; base A built
with the new parser, IL identical in all 547 assemblies, the same diagnostics, no internal error. Base B was not run (its IL dump
alone exceeds an hour). About 30 minutes from the first edit to the verified suite, one compile error on the way (the bootstrap's
CSharp → XSharp rename made an unqualified type name resolve to the new parser's red node); no output difference needed fixing.

**Findings.**

- **H1 Step 4a works as intended.** No downstream site broke: the side object answered every fact asked for these nodes,
  natively from the X# node, none threw. In 13.1 the two downstream breaks were the only failures; here there were none.
- **H2 The transformation tests the `XNode` of child results too.** Six places in the transformation look at the `XNode` of a C#
  node produced by a child (for example the old-style assignment `x = y` as a statement is recognised by `bin.XNode as
  BinaryExpressionContext`); four were in this family's reach and went silently wrong without a change. Step 4a's scope excluded
  the transformation, so these were not caught by the reference check. They move to facts like the downstream sites (OI-297).
- **H3 Parent-dependent facts are answered through the parent context.** The sequence-point choice (the 25 parent kinds), DEFINE
  initializer, direct argument, `?` statement and enclosing cast or member look at the parent; during the transition the parent is
  a context. In end state A they look at the X# parent's kind, so these facts are written once more per family.
- **H4 The hard part is the children's shapes, not the node's own code.** The RT assignment decides by the shape of its left
  side. The macro name (`&name`) was read natively from the X# tree, with the name's lowered node recorded by the bridge (a
  grandchild); the aliased fields (`FIELD->x`, `(area)->x`, `a->&x`) were left reading the child context (five reads, one write to
  the child's result), because natively they need the bridge's ~100-line alias case analysis moved into the lowering. One more
  shape difference appeared: `>>` is one RSHIFT token in the X# tree and two `>` in ANTLR (the side object keeps the second).
- **H5 The bridge's synthetic nodes stay on the old path.** The FOR statement's assignment or comparison (13.2 F3) has no X# node
  of its own; the bridge builds those contexts without a side object, and the old lowering handles them.

**Effort, revised.** The hard family converted in the same order of time as the easy one (13.1); what costs more is the shape
logic of the children, which lives in the bridge today (H4) and in the transitional parent answers (H3). With step 4a done, the
step-3 estimate of 13.3 holds: weeks of agent-driven work with checkpoints. The two calibrations together cover about 4 % of the
transformation (725 of 18,537 lines); the alias, macro and memvar forms, codeblocks and the FoxPro and XBase++ dialects are the remaining hard parts,
each needing its bridge cases moved into the lowering. A precondition to add before families move in numbers: OI-297 (child
`XNode` tests inside the transformation).

### 13.5 The lowering driver (step 3', OI-290): what it can save (2026-11-25)

**Question.** Step 3' would walk the X# tree and build ANTLR contexts only for subtrees not converted yet, so that converted
families stop paying the bridge. How much would that save, and when?

**Measurement.** A throw-away instrumentation of `XSharpLanguageParser.ParseCompilationUnitCore` logged, per file, the time of
lexing, preprocessing, the parse phase (for `xs` split into the green parse and the bridge), the error-analysis walk and the
transformation walk, and the allocations where the runtime counts them (.NET 9). Sums over all files of a compile (the compiler
parses files in parallel, so the sums are CPU time, not wall time). Patch kept outside the repo.

| | ANTLR | new parser + bridge |
|---|---:|---:|
| Base A, whole build (31 compiles, net472, compiler server), wall, best of 3 alternating runs | 84.5 s | 54.9 s (−35 %) |
| Base A, front end summed over all files | 230 s | 43.5 s |
| of which the parse phase | 200.5 s | 12.9 s (green parse 5.4 s, bridge 7.4 s) |
| of which the transformation walk | 16.7 s | 15.7 s |
| `XSharp.Core` with `xsc` on .NET 9, wall | 4.0 s | 1.6 s (−60 %) |
| `XSharp.Core` on .NET 9, parse phase summed / allocated | 18.3–20.4 s / 3.3 GB | 1.6–1.8 s / 72 MB (bridge 0.7–0.8 s / 51 MB) |

**Findings.**

- **D1 The driver is not a speed lever.** Its gain is bounded by the bridge: 7.4 s of 43.5 s front-end CPU on base A (17 %),
  spread over the parallel parse, about 1–2 s of a 55 s build (2–4 %). The bridge already removed ANTLR's parse, which was 87 % of
  the front end; what is left after it is dominated by lexing, preprocessing and the transformation's own work, which a driver
  does not touch.
- **D2 The gain would arrive late.** A parent still lowered by the old code reads its children through typed context fields
  (`context.Left.Get<...>()`) and some probe the child's shape (13.4 H4), so contexts can only be skipped for subtrees whose every
  node is converted. With expressions in every member, contexts disappear member by member only once the expression families and
  the statements are converted, that is close to the end of step 3, not family by family.
- **D3 The bridge's own cost is memory more than time.** On `XSharp.Core` the bridge allocates three times what the green parse
  does (51 MB vs 17 MB); this matters more for an IDE or language-server host than for a batch build.
- **D4 On .NET 9 the gain of the bridge is much larger.** ANTLR's parse allocates 3.3 GB for `XSharp.Core` there and the compile
  takes 4.0 s against 1.6 s with the new parser. A move of the compiler (or its server) to .NET 8+ makes the case for the new parser
  stronger, independent of the driver.
- **D5 Found on the way:** the .NET 9 compiler output is not deterministic, in both modes: the name of the static functions class
  uses `string.GetHashCode()`, randomized per process on .NET Core (OI-298).

**Decision proposal for OI-290.** Do not build the driver for speed. The bridge delivers nearly all of the speed; the driver
belongs to the end of step 3 (A), where it comes with the removal of the contexts and with the member-wise lowering of broken code
for the editor (section 10.2 point 3). For the case to the X# developers this is an argument for the bridge as it is: the speed
does not wait for step 3.

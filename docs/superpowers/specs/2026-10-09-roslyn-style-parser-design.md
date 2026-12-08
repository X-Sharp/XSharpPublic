# Replacing the ANTLR Front-End with a Roslyn-Style X# Parser

| | |
|---|---|
| **Status** | Draft — feasibility study and roadmap |
| **Date** | 2026-10-09 |
| **Scope** | Compiler front-end (`XSharpCodeAnalysis`), VS code model / LanguageService, CodeDom provider |
| **Out of scope** | Runtime macro compiler (`src/Runtime/MacroCompiler`), binder redesign, new language features |
| **Decision requested** | Approve Phase 0 (spike) and the gate criteria |

## 1. Goal and motivation

The primary motivation is **IDE quality**: incremental parsing, a full-fidelity syntax tree
(every character of the source is represented, including trivia) and a tree that exists
even for code with errors. Secondary benefits — a single parser for compiler and IDE,
removal of the ANTLR runtime and the Java build step, better error recovery — follow
from the same work.

**Success** means: the editor works on an incrementally updated X# syntax tree, the
compiler produces byte-identical output from the new front-end, and ANTLR can be
removed — delivered in independently releasable phases.

### Hard constraints

1. **Byte-identical output.** For syntactically valid code: identical IL, PDB/sequence
   points and diagnostics across all dialects. For invalid code: the *first* error
   (code + position) is identical; follow-up errors may differ. All "MUST REPORT ERROR"
   tests keep passing.
2. **Side by side.** ANTLR remains available as reference and fallback (compiler switch,
   VS option) until parity is proven.
3. **Preprocessor / UDC semantics unchanged.** `#command`, `#translate`, `#define`,
   `#ifdef`, `#include` behave exactly as today, in all dialects.
4. **No big bang.** Each phase is releasable on its own.

## 2. Current state (measured 2026-10-09)

All paths relative to `src/Compiler/src/Compiler/XSharpCodeAnalysis/` (XCA) unless noted.

### 2.1 Compiler pipeline

```
source → XSharpLexer (hand-written, ANTLR IToken) → XSharpPreprocessor (token stream)
       → XSharpParser (ANTLR 4.6.1, SLL then LL) → ANTLR parse tree
       → XSharpTreeTransformation{Core,RT,VO,XPP,Fox} (listener)
       → "pseudo-C#" Roslyn green nodes → C# binder / emit
```

| Part | Location | Size |
|---|---|---|
| Parser grammar | `Parser/XSharp.g4` | 1,532 lines, 189 rules, ~32 dialect predicates |
| Lexer grammar (token list only) | `Parser/XSharpLexer.g4` | 170 lines, ~330 token types |
| Generated parser/listener (checked in) | `Generated/` | ~35K lines |
| ANTLR runtime (bundled source, antlr4cs) | `Antlr4.Runtime/` | 201 files, ~40K lines |
| Hand-written lexer | `Parser/XSharpLexerCode.cs` | 2,768 lines |
| Preprocessor | `Preprocessor/` | 7,072 lines |
| Tree transformation | `Parser/XSharpTreeTransformation*.cs` | ~18.5K lines (Core 10.7K, RT 4.8K, Fox 1.5K, XPP 1.3K, VO 0.2K) |
| Post-parse checks | `Parser/XSharpParseErrorAnalysis.cs` | 1,147 lines |
| Parser orchestration | `Parser/XSharpLanguageParser.cs` | 690 lines |

Key properties:

- **The Roslyn tree is pseudo-C#.** Positions are synthetic. Each green node carries
  `XNode` (the originating ANTLR context/token) and `xflags`. Locations, line spans,
  pragma state and doc comments are resolved through `XNode`
  (`Syntax/CSharpSyntaxTree.cs` `GetXNode*`, `docs/Compiler/ParseTrees.md`).
- **The semantic layer reads the ANTLR tree.** ~20 XCA files (Binder_Operators,
  Binder_Invocation, Conversions, Source*Symbol, LocalRewriter_*, DiagnosticsPass, …) and
  ~14 Roslyn files inspect `XNode` / specific `XSharpParser.*Context` types.
- **No incremental parsing.** `oldTree`/`changes` are never used; `CSharpSyntaxTree.WithChangedText`
  has no XSHARP branch and would reparse an X# tree as C# (latent bug, not reached today).
- **No tree after syntax errors.** If parsing fails, the transformation is skipped and the
  compilation unit is empty (source as a bad token in skipped trivia).
- **Fragments are re-parsed with fresh ANTLR parsers**: attribute strings, interpolated
  string holes (inferred, unverified), preprocessor `#if` expressions, and the debugger
  expression evaluator (`XSharpEvaluator/XSyntaxHelpers.cs`).
- **Hook point**: `CSharpSyntaxTree.ParseText` dispatches on file extension to
  `XSharpLanguageParser`; 234 Roslyn files contain `#if XSHARP` code.

### 2.2 Consumers outside the compiler

| Consumer | Uses | ANTLR parse tree | Coupling |
|---|---|---|---|
| VS LanguageService | `XSharp.VSParser` lexer tokens | no | 25 files, ~393 `XSharpLexer.*` refs |
| XSharpCodeModelXs | lexer tokens + hand-written **`XsParser.prg`** (4,287 lines) | dead code only (`SourceWalkerAntlr.prg`, `USEANTLR` undefined) | 37 files, ~1,094 `XSharpLexer.*` refs |
| CodeDomProvider (WinForms designer) | `VsParser.Parse` + listeners | **yes** | 5 files, ~3K lines, ~120–210 context refs |
| Debugger expression evaluator | full compiler | via ANTLR parser + transform | 1 file |
| UDCTester | `VsParser.Lex` | no | 1 file |
| VOXporter, VFPXPorter, XPorter, CodeGenerator | — | no | none |
| Runtime MacroCompiler | own lexer/parser, forked preprocessor copy | no | none |

**The editor does not use the ANTLR parser.** On every buffer change the classifier
re-lexes the whole buffer (`XSharpClassifier.ClassifyBuffer`, on the UI thread at idle
priority) and `XsParser` re-parses the whole token list. Completion re-lexes and
re-parses the current member for locals. There is no incremental lexing or parsing.

`XSharp.VSParser.dll` is built from the same folder as the compiler
(`XSharpVSParser.csproj`, `VSPARSER` define) and contains lexer, preprocessor, ANTLR
parser and runtime, with Roslyn types replaced by stubs (`VsParser/Stubs.cs`).

### 2.3 Tests

- `src/CompilerTests`: ~1,200 end-to-end applications (compile and run), including a
  "MUST REPORT ERROR" group.
- `XSTestCodeAnalysis`: custom harness (`CompileAndRun*`).
- `XSTestParser`: ad-hoc console tester.
- No grammar-level or parse-tree golden-file tests exist.

## 3. Options considered

### A. X# syntax tree + lowering (chosen)

A Roslyn-style hand-written lexer/parser produces a real X# syntax tree (own green/red
nodes and `XSharpSyntaxKind`, full fidelity, error recovery, incremental). A lowering step
produces the **same pseudo-C# green nodes** as today, so binder and emit stay unchanged.
The tree serves the IDE, the CodeDom provider and the compiler.

### B. Full Roslyn language (rejected for now)

X# nodes bound directly, without pseudo-C#, comparable to VB in Roslyn.

Rejected because:
- the C# binder is typed on C# syntax throughout; Roslyn's VB is a separate compiler that
  shares only the core layer, so B amounts to a new binder or a rewrite of ~234 modified
  Roslyn files;
- it cannot satisfy byte-identical output or side-by-side operation, and cannot be
  delivered incrementally;
- it enlarges the X# delta that every Roslyn rebase must carry;
- it does not give IDE features for free: Roslyn's IDE layer (`Features`, `Workspaces`)
  is implemented per language, and the X# VS integration does not use a Roslyn workspace.

A is a prerequisite for B. **Revisit B** only if the X#↔C# mapping demonstrably blocks
required IDE features.

### C. Keep ANTLR, make the IDE path incremental (fallback)

Incremental per-line lexing plus re-parsing only the affected member in `XsParser`.
Cheap and quick, but gives no full-fidelity tree, no compiler error recovery and no
single parser. **C is the fallback if Gate 0 fails.**

## 4. Target architecture

```
Source text
   │
   ▼
XSharpLexer (existing)
   │  phase 1: ANTLR IToken → adapter → green SyntaxToken + trivia
   │  later:   native green tokens, incremental relex (only if measurements require it)
   ▼
[Preprocessor] ── compiler mode only (UDC expansion, #include, #ifdef)
   │              IDE mode: raw stream, UDC invocations marked
   ▼
XSharpLanguageParser (new, recursive descent)
   │  dialect via XSharpParseOptions, error recovery, blender for incremental reparse
   ▼
X# syntax tree (XSharpSyntaxNode, XSharpSyntaxKind)
   │  IDE mode: ToFullString() == source text
   ├──► IDE adapter → XSourceEntity / blocks / locals           [Phase 1]
   ├──► CodeDom adapter → CodeDOM for the WinForms designer     [Phase 2]
   └──► Lowering → pseudo-C# green nodes → binder / emit        [Phase 3]
             records a bidirectional X# token ↔ C# node map
```

Principles:

- **One tree, three consumers**, each with its own adapter.
- **Binder unchanged.** It keeps working on pseudo-C#; this is what makes byte-identical
  output verifiable.
- **Two input modes.**
  - *IDE mode*: original token stream, all trivia kept, UDC invocations as opaque
    `UdcStatementSyntax` nodes, incremental.
  - *Compiler mode*: preprocessed token stream; positions map back to source through the
    preprocessor's existing token links (`SourceSymbol`).
- **Incremental reuse is restricted.** A reparse reuses nodes only if the edit does not
  touch a preprocessor directive, a UDC definition or an include. Otherwise it does a full
  reparse, which still must be faster than today's relex + `XsParser`.
- **Assembly.** The parser lives in `XSharp.CodeAnalysis`, built on Roslyn's real
  `GreenNode` / `SyntaxNode` / `SyntaxToken` infrastructure. The code model references
  `XSharp.CodeAnalysis` (already loaded in VS by ProjectPackage and the debugger).
- **Find references / rename** are not part of this project, but the design must enable
  them: X# token → C# node → `SemanticModel.GetSymbolInfo`, with candidates found by a
  case-insensitive identifier scan over X# trees.

## 5. Components

### 5.1 Syntax model

> **Naming note.** The type names in this spec are descriptive. The real types use the
> prefix `Xs` (`XsSyntaxKind`, `XsSyntaxNode`, `XsSyntaxTree`, `XsLanguageParser`):
> - `XSharpLanguageParser` already exists.
> - The bootstrap compiler rewrites `CSharpSyntaxTree` / `CSharpSyntaxNode` to
>   `XSharpSyntaxTree` / `XSharpSyntaxNode` in the shipped assembly.
>
> New code must not contain the substring `CSharp` in its own identifiers.

- `XSharpSyntaxKind`: a new enum, separate from C# `SyntaxKind` so `RawKind` values
  cannot collide.
  - Token kinds mirror the existing `XSharpLexer` token types 1:1, so existing
    token-based code stays readable.
  - Node kinds are defined per construct.
- Green nodes derive from `GreenNode`, red nodes from `SyntaxNode`; tokens and trivia
  use the standard Roslyn types.
- Node classes are generated from a definition file, in the style of Roslyn's
  `Syntax.xml` (see O1).
- One node type per language construct, not per ANTLR rule.
  - Dialect-specific constructs get their own kinds, e.g. FoxPro `DEFINE CLASS`, XPP
    `CLASS` / `INLINE METHOD`, VO `ACCESS` / `ASSIGN`.
  - Shared constructs exist once.
- Namespaces `XSharp.Syntax` and `XSharp.Syntax.InternalSyntax`, kept clearly separate
  from the pseudo-C# nodes.

### 5.2 Token adapter (Phase 1)

- Converts `XSharpLexer` `IToken`s into green `SyntaxToken`s.
- Hidden-channel tokens become leading or trailing trivia: whitespace, comments, line
  continuations, and XML doc comments as structured trivia.
- Code excluded by `#ifdef` becomes `DisabledTextTrivia`.
- In raw mode, preprocessor lines become directive trivia.

### 5.3 Parser

- Hand-written recursive descent, with precedence climbing for expressions.
- Split into partial classes: Declarations, Statements, Expressions, Types, Attributes,
  Dialect.Fox, Dialect.Xpp, Dialect.VO.
- ANTLR semantic predicates become explicit checks on `Options.Dialect`. Positional
  keywords continue to be resolved in the lexer.
- `EOS` is the primary statement boundary, which simplifies both recovery and
  incremental reuse.
- Entry points:
  - `ParseCompilationUnit`, `ParseFoxCompilationUnit` (see O2).
  - `ParseExpression`, `ParseStatement`, `ParseAttributeBlock`. These replace every
    fragment re-parse listed in 2.1.

### 5.4 Error recovery

- Missing tokens are synthesized with `IsMissing`; unexpected tokens become
  `SkippedTokensTrivia`.
- Resync points are `EOS` and entity keywords (`CLASS`, `METHOD`, `FUNCTION`,
  `END CLASS`, …).
- A complete tree is always produced, including for invalid code.
- Error codes are reused from `XSharpErrorStrategy` / `ErrorFacts`. The first error must
  match ANTLR in code and position (constraint 1).

### 5.5 Incremental parsing

- A blender reuses unchanged subtrees at entity and statement granularity, following
  Roslyn's `Blender`.
- Relexing restarts at the start of the edited line. Per-line lexer state is kept for
  constructs that span lines: block comments, `TEXT…ENDTEXT`, continuations.
- Edits touching a PP directive, UDC definition or include trigger a full reparse.
- API: `XSharpSyntaxTree.ParseText(text, options, mode)` and `WithChangedText(...)`. Adding
  the XSHARP branch fixes the latent C# fallback.

### 5.6 Adapters and ports

| Component | Replaces | Phase |
|---|---|---|
| IDE adapter → `XSourceEntity` / blocks / locals | `XsParser.prg` (4.3K) | 1 |
| CodeDom adapter | `XSharpTreeDiscover*` listeners (~3K) | 2 |
| Lowering → pseudo-C# + bidirectional map | `XSharpTreeTransformation*` (18.5K) | 3 |
| Post-parse checks as X# tree walker | `XSharpParseErrorAnalysis` (1.1K) | 3 |
| Binder/symbol `XNode` / context checks (~34 files) | `XRuleContext` type tests (`NamedArgumentContext`, …) | 3 |
| PP `#if` expressions, attribute/interpolated fragments, debugger evaluator | `new XSharpParser(...).expression()` | 3 |
| Remove ANTLR runtime (40K), grammar, generated code, jar build step | — | 4 |

## 6. Phases and gates

Effort figures are rough planning estimates in person-months (PM). Phase 0 calibrates them.

### Phase 0 — Spike (4–6 weeks)

- **Build:**
  - Token adapter and the syntax model with its generator (answer O1).
  - Parser for expressions, statements and `FUNCTION` / `CLASS` / `METHOD` in the Core
    and VO dialects.
- **Measure:**
  - Parse time on a corpus (Runtime, VOSDK, CompilerTests) against lex + `XsParser` and
    against ANTLR + transform.
  - Incremental reparse time after a one-character edit.
  - Load time of `XSharp.CodeAnalysis` in the code model.
  - How often edits touch UDC tokens.
- **Gate 0:**
  1. Full parse is at least as fast as today's lex + `XsParser`.
  2. Incremental reparse after a typing edit takes under 10 ms on a 10,000-line file.
  3. Effort extrapolated from the spike is within ±50% of this plan.
- **If Gate 0 fails:** stop and pursue option C.

### Phase 1 — IDE: replace `XsParser` (6–9 PM)

- **Build:**
  - Full grammar for all dialects in IDE mode.
  - IDE adapter.
  - Classifier, outlining and keyword matching on the incremental tree.
  - Selectable via a VS option, with `XsParser` remaining the default.
- **Gate 1:**
  1. Entity / block / local lists equal `XsParser`'s on the full corpus. Every
     difference is reviewed and allowlisted as a bug fix.
  2. The Gate 0 performance targets are met in the real editor.
  3. One release cycle as opt-in.
- **Then:** make the new parser the default. One release later, remove `XsParser.prg`
  and `SourceWalkerAntlr.prg`.

### Phase 2 — CodeDom (1–2 PM)

- **Build:** CodeDom adapter on the X# tree.
- **Gate 2:** designer round trip (load + save) is byte-identical on a corpus of WinForms
  forms.
- **Then:** `VsParser.Parse` has no external consumers left.

### Phase 3 — Compiler (12–18 PM)

- **Build:**
  - Compiler mode.
  - Lowering with the bidirectional map, ported file by file: Core → RT → VO / XPP / Fox.
  - Ports from 5.6: post-parse checks, binder `XNode` access, fragment entry points and
    the debugger evaluator.
  - Switch `/parser:antlr|xs`, with `antlr` as the default.
- **Gate 3:**
  1. The `SaveAsCSharp` dump is identical on all CompilerTests and on the X# runtime
     sources.
  2. IL and PDB / sequence points are byte-identical.
  3. Diagnostics are identical on valid code; the first error is identical on invalid code.
  4. All "MUST REPORT ERROR" tests pass.
  5. Compile time is no worse than with ANTLR.

### Phase 4 — Switch-over and cleanup (2–3 PM)

- One release with `xs` as the default and `antlr` as a fallback.
- Then remove ANTLR: the runtime, the grammar, the generated code, the parser part of
  `XSharp.VSParser`, and the Java/jar build step.

**Total: roughly 2–3 person-years**, about half of it in Phase 3. Phases 1 and 2 deliver
value on their own. If Phase 3 is never started, ANTLR simply stays in the compiler.

## 7. Testing strategy

### 7.1 Differential testing (primary oracle)

- **Phase 1:** compare `XsParser` and the new parser field by field on entities, blocks
  and locals: name, kind, span, type, parameters.
- **Phase 2:** compare CodeDom output from the old and new paths, plus designer round
  trips.
- **Phase 3:** compare `SaveAsCSharp` dumps between ANTLR and the new parser, then IL
  (`ilspycmd` or metadata/IL hash), PDB and diagnostics.
- **Tooling:** a command-line runner (successor of `XSTestParser`) walks the corpus and
  writes a diff report. Accepted differences go into an allowlist, each with a reason.

### 7.2 Corpus

- CompilerTests (~1,200 applications, all dialects).
- The X# runtime and VOSDK.
- X# tools: the code model and VOXporter.
- `src/Common/*.xh`.
- Optionally, anonymized customer code.

### 7.3 New parser tests

- Golden files: source → tree dump, per construct and dialect.
- Round trip: `tree.ToFullString() == source` for every corpus file in IDE mode.
- Incremental: for random edits, the result of `WithChangedText` must be structurally
  equal to a fresh parse.
- Recovery: corpus files truncated at every N-th token must never throw, must always
  yield a tree, and spans must stay monotonic.

### 7.4 Performance

- BenchmarkDotNet suites for full parse, incremental reparse and memory per file.
- The Phase 0 numbers are the baseline; re-run at every gate.

### 7.5 Existing suites

`RunCompilertests.cmd` and the runtime tests run unchanged. From Phase 3 on, CI runs them
twice: once with `/parser:antlr` and once with `/parser:xs`.

## 8. Risks

| # | Risk | Impact | Mitigation |
|---|---|---|---|
| R1 | Implicit grammar knowledge: 32 predicates, SLL/LL fallback and ambiguity resolution define undocumented behaviour | Subtle parse differences | Corpus-wide differential tests; port rule by rule, cross-referencing the ANTLR rule in the parser code |
| R2 | Parallel grammar changes (48 commits to `XSharp.g4` since 2024) | Double work, drift | PR checklist: language changes in Phases 1–3 must update the new parser too; keep Phase 3 short |
| R3 | UDC / preprocessor limits incremental reuse | More full reparses than planned | Measure UDC edit frequency in Phase 0; full reparse must be fast enough on its own |
| R4 | Special cases in the 18.5K-line transformation (codeblocks, memvars, late binding, Fox arrays) | Phase 3 underestimated | Port file by file with a dump comparison after each step |
| R5 | Synthetic positions today feed locations, sequence points and PDB data | Debug-info differences | PDB / sequence-point comparison is part of Gate 3 |
| R6 | Memory of full-fidelity trees in VS | Higher VS memory use | Keep trees only for open documents; the background model walker discards them after the adapter runs |
| R7 | Loading `XSharp.CodeAnalysis` in the code model | Load time, version coupling | Already loaded by ProjectPackage and the debugger; measure in Phase 0 |
| R8 | Small team, 2–3 person-years | Stalls after Phase 1 | Phases 1–2 stand alone; Phase 3 gets its own go/no-go decision |

### Known limitations (by nature, any approach)

- Names that exist only after UDC expansion have no unique source location and cannot be
  renamed safely.
- Late-bound calls on `USUAL` and macro (`&`) expressions have no static symbol.
- Compiler-generated members (the `Functions` class, merged `ACCESS` / `ASSIGN`
  properties, implicit constructors) map many-to-one or one-to-many onto source.

## 9. Open questions (resolve in Phase 0)

- **O1** Can Roslyn's syntax generator (`Syntax.xml` → node classes) be reused for X#
  kinds, or is a custom generator needed?
- **O2** FoxPro as a separate entry point (`foxsource`, as today) or as a dialect branch
  of one compilation-unit parser?
- **O3** Does `XSharp.VSParser.dll` stay as a lexer-only assembly for the LanguageService,
  or does everything move to `XSharp.CodeAnalysis`?
- **O4** Should a later merge of the runtime macro compiler's parser be recorded as a
  follow-up option?

## 10. Glossary

| Term | Meaning |
|---|---|
| Green / red node | Roslyn's immutable, position-free internal nodes (green) and the parented, positioned public wrappers (red) |
| Full fidelity | The tree reproduces the source text exactly, including whitespace and comments (trivia) |
| Trivia | Non-semantic text attached to tokens: whitespace, comments, directives, skipped tokens |
| Blender | Roslyn component that mixes reusable old nodes with newly lexed tokens during incremental parsing |
| Pseudo-C# | The C# green nodes the X# front-end produces today and the binder consumes |
| `XNode` | Link from a pseudo-C# green node back to its originating ANTLR context / token |
| UDC | User-defined command (`#command` / `#translate`) |
| Lowering | Here: translating the X# syntax tree into pseudo-C# green nodes |
| SLL / LL | ANTLR's fast and full prediction modes; X# tries SLL first and falls back to LL |

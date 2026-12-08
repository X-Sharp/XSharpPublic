# The Native Lexer as a Selectable Engine of the Compiler (OI-241, first stage) — Design

| | |
|---|---|
| **Date** | 2026-11-27 |
| **Branch** | `feature/parser-phase1-diff` (local), after merging `hpetriffer/compiler-front-end-study-next` into it |
| **Open item** | OI-241 (two lexer engines can drift); this is its first stage: the native engine selectable in the compiler, the old engine kept |
| **Audience** | the X# developers: the whole branch (IDE parser, compiler bridge, this) is shown to them as one piece |

## 1. Intent

Today the X# code base has two lexer engines that must lex identically: `XSharpLexer.NextToken` (`Parser/XSharpLexerCode.cs`,
used by the compiler, the old IDE path and the debugger's evaluator) and `XsNativeLexer` (OI-145, used by the new IDE path).
The parity gate keeps them equal, but every lexing change has to be made twice (OI-241, `EXTENDING.md` §1).

The end state is one engine. This stage makes the native engine **selectable in the compiler** while the old engine stays the
default and stays in the code, so that:

- the X# developers can see and measure the compiler running on the native lexer, with and without the new parser;
- users can opt in, and switch back without a reinstall;
- removing the old engine later (OI-241 step 6) is a separate decision after field experience.

Success: with the native engine the compiler's output is unchanged (same evidence as the compiler bridge), every difference
can be found with a verify mode, and the speed is measured.

## 2. Goals, non-goals, anti-goals

**Goals**

- G1. `XSharpLexer` gets a second engine: in "native" mode it lexes its input with `XsNativeLexer` and hands out the same
  `XSharpToken`s, flags and lexer errors as the old engine. Callers do not change (approach A, §4).
- G2. The engine is chosen per compilation through the parse options; default: the old engine.
- G3. A verify mode lexes with both engines, uses the old engine's result, and reports every difference.
- G4. Switches as for the bridge: `/lexer:antlr|native|native-verify` (hidden), environment variable `XSHARP_LEXER`, MSBuild
  property `XSharpLexer` (both targets files, `Xsc` task parameter). `/parser:xs` and `/parser:xs-verify` select the native
  engine unless `/lexer` (or `XSHARP_LEXER`) says otherwise; `/parser:antlr` (the default) keeps the old engine.
- G5. Evidence (§6) and timings (§7), written up in a report and in `open-items.md`.

**Non-goals**

- Removing the old engine or `XSharpLexer.g4` (OI-241 step 6).
- Changing the compiler's behaviour on broken directives (OI-252): the compiler's preprocessor keeps throwing as today.
  Apart from the include cache partition (§5.3a) the preprocessor is not changed.
- Sharing the `#if` evaluation or include handling between the compiler's preprocessor and the native conditionals pass
  (OI-241 step 7); the IDE's native services (`XsNativeLexerServices`, header cache, conditionals pass) are not used by the
  compiler.
- `XSharp.VSParser` (the old IDE path and the code model): it does not compile `XSharpSyntax\**` and keeps the old engine
  (`#if !VSPARSER`).
- The runtime's macro compiler (its own lexer).
- A setting in the VS project property pages.

**Anti-goals (a failure even if it works)**

- Any change of compiler output with the default settings.
- A comparison tool that silently compares the native engine with itself: the parity checks, `XsOracle`, `TokenParity`,
  the IDE's ANTLR probes and every test that builds an `XSharpLexer` to compare against the native lexer must keep getting the
  old engine (§5.4).
- A process-wide switch: two compilations in one compiler-server process with different settings must each get their own
  engine, includes included (§5.3a).

## 3. Constraints

- Compiler code (`XSharpCodeAnalysis`): the change joins the OI-251 sign-off list; additive, existing constructors and
  signatures stay.
- No new identifiers containing "CSharp" in XCA (the bootstrap rename).
- `XSharp.VSParser` and `XSharpEvaluator` must still build; the evaluator references `XSharp.CodeAnalysis` and gets the old
  engine because it never sets the option.
- The compiler server reads environment variables once at its start (OI-285); per-compilation selection goes through
  `/lexer` / the MSBuild property. (Corrected in the final review: `XSHARP_PARSER` is read once per process, a `Lazy` in
  `CompilerBridge`, while `CompilerLexer.Resolve` reads `XSHARP_LEXER` and `XSHARP_PARSER` on every command line it parses.
  The effect is the same in production: both read the server's own environment, which does not change after its start.)
- Code files CRLF, UTF-8 with BOM; docs LF, English.

## 4. Approaches

- **A — switch the engine inside `XSharpLexer` (chosen, user 2026-11-27).** `XSharpLexer` decides on its first `NextToken`
  which engine to run, from its `Options`. All `XSharpLexer` users in `XSharp.CodeAnalysis` follow, including the includes
  the compiler's preprocessor lexes through `XSharpLexerServices.LexInclude` (`new XSharpLexer(stream) { Options = options }`)
  and the snippets the tree transformation lexes (`XSharpTreeTransformationCore`, two `XSharpLexer.Create` calls). The
  preprocessor keeps its own services, so its behaviour on broken directives is today's. It is the end form of OI-241
  (`XSharpLexer` as an adapter over one engine).
- **B — switch only in the compiler's parse path** (`XSharpLanguageParser` lexes through `XsAntlrTokens.Produce`; the
  preprocessor gets new compiler-specific `IPPLexerServices` that lex includes natively). Smaller surface, but needs a second
  set of include services with today's compiler behaviour, and the tree-transformation snippets and other `XSharpLexer` users
  keep the old engine. Not chosen.
- Rejected earlier: a shared core extracted from `XSharpLexerCode` (OI-145 spec §3); tying the engine to `/parser` only (no way
  to tell a lexer difference from a parser difference).

Why A: one place, no second include-service implementation, the compiler's preprocessor untouched except for one include cache partition (§5.3a), and the step to OI-241's
end state is only the deletion of the old path.

## 5. Design decisions

### 5.1 Merge first

`hpetriffer/compiler-front-end-study-next` (compiler bridge phases 1–4, OI-285 MSBuild property, step 4a `IXNodeFacts`, the
case document for the X# developers) is merged into `feature/parser-phase1-diff` (a merge commit, not a rebase: the user wants
the whole branch shown; the study branch forked from `e9925c2848`, six commits before the head). Expected conflict:
`docs/superpowers/open-items.md` (both sides added items; the study branch owns OI-278..298, this branch's OI-299; next free
OI-300). After the merge, before any change: the Syntax suite, LanguageService.Tests, the compiler suite in `antlr` and
`xs-verify` mode, and gate 2 (`Bench --bridge-trees --gate`) green, so later failures are this work's.

### 5.2 Selecting the engine

- New option `LexerMode` next to `ParserMode` in `XSharpSpecificCompilationOptions` / the parse options, parsed from
  `/lexer:` in `XSharpCommandLineParser` (hidden, like `/parser`).
- Resolution: explicit `/lexer` wins; else `XSHARP_LEXER`; else derived from the parser mode (`xs`, `xs-verify` → native;
  otherwise antlr). Unknown values → antlr. **The resolution runs once, where the compiler parses its command line, and the
  result is stored in the options** (builder check, author's call): `XSharpLexer` never reads an environment variable. So
  `XSHARP_LEXER` / `XSHARP_PARSER` set on a developer machine cannot move the debugger's evaluator, the IDE, the Bench or a
  test to the native engine; only a compilation whose command line was parsed with the variable set gets it. (The parser
  mode keeps its own lazy environment read in `CompilerBridge.ModeFor`; the lexer mode derived from it is resolved from the
  same value at command-line time.)
- `XSharpLexer` reads the resolved mode from its `Options` at its first `NextToken`. A lexer without options, or with options
  that do not ask for native, runs the old engine: so the evaluator, `VsParser` (which has no native engine at all) and every
  tool that does not opt in stay on the old engine.
- An explicit override for the comparison tools (§5.4): an internal property on `XSharpLexer` that forces the old engine.

### 5.3 The native engine inside `XSharpLexer`

- On the first `NextToken` in native mode the lexer reads its whole input (`_input`, an `AntlrInputStream`; its name is the
  file name), runs the native lexer with the lexer's own settings (`Options`, `IsScript`, `IsMacroLexer`, dialect) and produces
  the `XSharpToken`s with the existing producer (`XsAntlrTokens.Produce` / the producer behind it, OI-255), then serves them one
  by one from `NextToken`, the EOF token last.
- The tokens must be what the old engine produces for this lexer instance: the same token factory output, `TokenSource` /
  `InputStream` pointing at this lexer and its input, the same type, channel, text, start/stop, line, column, token index and
  source name; the include flags and properties the callers read (`HasPreprocessorTokens`, `HasPPDefines`, `HasPPIfdefs`,
  `HasPPIncludes`, `HasPPRegions`, `HasPPMessages`, `HasPPUDCs`, `HasPPMacros`, `MustBeProcessed`, `HasDocComments`, ...);
  and `LexErrors` with the same messages, positions and order.
- The include lexer of the compiler's preprocessor does **not** set `IsScript` / `IsMacroLexer` (OI-251 (a)); the native
  engine follows the lexer's properties, not the options' kind, so includes lex as today. Today `XsNativeLexer` takes script
  and macro mode from the options (`options.Kind`, `options.MacroScript`): it needs a way to take them from the caller (a
  constructor parameter or an options copy); an implementation task (builder check).
- `XsAntlrInput` does not carry every flag listed above yet, and the tree transformation's snippets set an offset (`OffSet`)
  on the lexer: both must be supported in native mode (builder check; implementation tasks).
- Members of the ANTLR `Lexer` base that callers may use besides `NextToken` (`Line`, `Column`, `Reset`, `Token`, `Text`,
  `GetAllTokens`, error listeners, modes, ...): the builder inventories the actual uses in `XSharp.CodeAnalysis` and
  `XSharpEvaluator`; used members get a native-mode equivalent, unused ones throw `NotSupportedException` in native mode
  (fail loudly, never a silent wrong answer).
- A native-engine exception is not caught silently: in native mode it propagates as an old-engine exception would (the
  compiler reports `ERR_Internal` as today); in verify mode it is reported as a difference and the old result is used.

### 5.3a The include cache is split by engine

`XSharpPreprocessor.PPIncludeFile` keeps one process-wide cache of lexed include files; on the compiler's path
(`XSharpLexerServices`) its key is the plain file name (`includeCachePartition` returns null). Under approach A the old and the
native engine would share entries, including the standard header: in a compiler-server process a native compilation would
reuse tokens an old-engine compilation lexed, and the reverse, and `native-verify` would not lex a cached include again.
Decision (builder check, author's call): `XSharpLexerServices.IncludeCachePartition` returns a partition name for a lexer in
native or verify mode (e.g. `"native-lexer"`, `"verify-lexer"`) and keeps null (today's keys) for the old engine. This is a
one-line change inside the hook that OI-251 already lists (the partition mechanism exists since OI-238); old-engine behaviour
is unchanged. Verify mode verifies each include once per process (the first lex of it in that partition), which is enough
because the cache key holds the file and its write time. Timings run each mode in its own process (and restart the compiler
server between modes, OI-285).

### 5.4 Comparison tools keep the old engine

Every place that builds an `XSharpLexer` to compare against the native lexer forces the old engine explicitly:
`XSharpSyntax.Shared/TokenParity.cs`, `XSharpSyntax.Ide/XsOracle.cs`, `XsAntlrLexCounters` (the IDE's ANTLR sites),
`XsNativeKeywords` (reads the tables of an `XSharpLexer`), the Bench parity modes and the tests (`LexParityTests`, ...). A test
asserts that these get the old engine even when the options ask for native.

### 5.5 Verify mode

`native-verify`: the lexer runs both engines, serves the old engine's tokens, and on a difference writes one line per lexer
(file name, first differing token index, both tokens) to the console output (as `/parser:xs-verify` does for an ANTLR
fallback) and counts it; tokens, the flags of §5.3 and `LexErrors` are compared. Includes are lexed by their own lexers, so
they are verified too.

## 6. Evidence

The bar is the compiler bridge's (case document §3), re-run for the native engine:

- Compiler test suite in the modes `antlr`, `lexer native`, `xs` (now with the native lexer), `xs` with `/lexer:antlr`, and
  `native-verify`: `LogBroken.Log` byte-identical, the `Compiling test` / `Exit code` lines of `LogFixed.Log` identical, no
  verify difference.
- `XSharp.Core` with `/deterministic`: DLL and PDB byte-identical between `antlr` and the native lexer (with both parsers).
- Whole runtime and both external bases (base A, base B): the same diagnostics and identical IL with the native lexer.
- Broken directives: a compiler test (or a scripted check) with the G4 shapes shows identical diagnostics with both engines.
- Parity checks unchanged (still old vs native), and the §5.4 test.
- Syntax suite, LanguageService.Tests green; `XSharp.VSParser` and `XSharpEvaluator` build.

## 7. Timings

On P-cores (`--affinity` / pinned process), alternating runs, best or median of at least three:

- the lex step alone over the repo corpus and base A (compiler options, both engines);
- `XSharp.Core`: cold `xsc` (net472), compiler server, `xsc` on .NET 9;
- base A rebuild (31 compiles);
- for each: `antlr`/old lexer, `antlr`/native lexer, `xs`/old lexer, `xs`/native lexer.

Base B rebuild is optional (over two hours on E-cores).

## 8. Left to the builder

- Where exactly the mode is stored and resolved (mirror `ParserMode` / `CompilerBridge.ModeFor`).
- Whether the native path reuses `XsAntlrTokens.Produce` directly or a lower-level producer that keeps this lexer as the token
  source.
- The format of the verify message, the inventory of §5.3, the test names.
- Splitting the work into tasks and commits (the compiler part as its own commits, for the OI-251 sign-off).

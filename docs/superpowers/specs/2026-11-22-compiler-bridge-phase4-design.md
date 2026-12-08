# Compiler Bridge Phase 4: The Compiler Switch — Design

| | |
|---|---|
| **Status** | Approved by the user (2026-11-22); implemented, parts A–C done, results in the bridge report §13 |
| **Date** | 2026-11-22 |
| **Parent** | study `2026-11-22-compiler-front-end-study.md` §5.1, §5.4, §6.1 phase 4; bridge report §10–§12; phase 2 spec (part C moved here) |
| **Branch** | `hpetriffer/compiler-bridge-prototype`, local; **merged only after the X# developers' go** (user, 2026-11-22) |

## 1. Intent

Let the compiler parse a file with the new parser plus the bridge instead of ANTLR, behind a switch whose default is today's
ANTLR path, with a per-file fallback to ANTLR. Everything after the parse (`XSharpParseErrorAnalysis`, the tree
transformations, binder, emit) is unchanged and receives the same context objects it receives today (gate 2 guarantees the
equality on all corpora).

## 2. Where it goes

`XSharpLanguageParser.ParseCompilationUnitCore` (`XSharpCodeAnalysis/Parser/XSharpLanguageParser.cs`): the only change is where
`tree = buildTree(parser)` runs. With the switch on, for `source` / `foxsource` (not `script` / `macroScript`, not the fragment
parses inside the transformation), the preprocessed token list goes to `XsSyntaxTree.ParseTokens(..., Compiler, pragmaOptions)`
and the bridge; the result becomes `tree`. The `XSharpParser` object is still created (the error analysis and the transformation
take it for its options), it just does not parse.

## 3. Decisions (proposals)

1. **Switch**: an environment variable `XSHARP_PARSER` (`antlr` default, `xs`, `xs-verify`), read once per process, plus a hidden
   command-line option `/parser:antlr|xs|xs-verify` that overrides it. The variable lets whole solution builds and CI run either way
   without project changes (study §5.1); the option is for single compiles and tests.
2. **Fallback per file (study §5.4 (a))**: the ANTLR path runs as today when the new parser reports any diagnostic (so syntax errors
   keep ANTLR's messages exactly), when the bridge throws (a form it does not cover, an internal error), or when the token map does not
   hold. A fallback is silent by default and reported with `/verbose`. Under `xs-verify` ANTLR also parses every file and the two trees
   are compared with the gate-2 comparison; a difference is reported as a warning (an internal diagnostic) and ANTLR's tree is used.
3. **The bridge moves into `XSharp.CodeAnalysis`** (`XSharpSyntax/Bridge/`, internal): `ContextBridge*` and the token map. The Bench
   runner, the comparison, the allowlist and gate 2 stay in the Bench tool and call the moved bridge (the Bench has InternalsVisibleTo).
   Move as it is first (red tree + token map), compiler tests green, then **part C**: the walk over the green tree without the token map
   (the cursor already gives each token's ordinal), measured against the red version, gate 2 as the safety net.
4. **No change of compiler behaviour with the default**: `antlr` is the default; with `antlr` no new code runs.

## 4. Verification

1. Gate 2 on all corpora with the moved bridge (unchanged results).
2. Compiler test suite (`RunCompilertests.cmd`) with `XSHARP_PARSER=antlr` and `=xs`: identical `LogFixed.Log` / `LogBroken.Log`
   (study §5.2 gate 3); then with `xs-verify`: no tree difference reported.
3. Build `XSharp.Core` (and as time allows the runtime) with both switches and compare the output assemblies (`/deterministic`):
   identical bytes (study gate 4, first step).
4. Time: a cold and a warm `xsc` on `XSharp.Core` with both switches (study §4.2).

## 5. Non-goals

The fragment entry points (interpolated strings, attribute strings, `#if` expressions), scripting and the macro compilers (study G2);
changing the default; the release steps (study phases 5, 6).

# Phase 1, IDE Integration: No Old-Lexer Fallback on the New Path (OI-159, `SwitchToLexer`)

| | |
|---|---|
| **Status** | Approved by the user 2026-11-12 (including N5, N6 and the calls N4, N7, N8 and F2) |
| **Parent** | `specs/2026-11-09-parser-phase1-last-old-lexer-reads-design.md` (the bridge, the UDC decision in the parser) |
| **Open items** | Takes OI-159 and OI-219; touches OI-127 (the stack guard stays as a backstop) |
| **Branch** | `feature/parser-phase1-diff`, local commits only |

## 1. Intent

The user's goal stays: **the old lexer (XSharp.VSParser) must be able to go away from the editor completely; until then
the option `XSettings.UseNewParser` stays switchable both ways.** After OI-181 / OI-191 the new path reads the old lexer
only in its safety nets, which run when the new parser or one of its consumers fails. This step replaces those safety nets
with ones that use only the new parser's own lexer, and makes the most likely failure (deep nesting) no failure at all.

### 1.1 Decisions

| ID | Topic | Decision |
|---|---|---|
| N1 | What the user sees when the new parser fails on a file (user, 2026-11-12) | **The last good result stays**: entities, dropdowns, regions and the code model's entries stay those of the last successful parse until a parse succeeds again. **Colors come from the new lexer alone** (no tree refinements). If no parse of the file ever succeeded: an empty model and lexer-only colors. Every such case is counted and logged once per file. |
| N2 | Deep nesting (user, 2026-11-12, approach A) | **A fixed depth counter in the parser** (OI-159): at the limit the parser stops descending; the member keeps its header, the part of its body from the limit on becomes skipped tokens with one diagnostic, and the file goes on normally at the next member. Deterministic (same text, same tree on any thread, Debug or Release). The OI-127 stack guard stays as a backstop; when it fires, N1 applies. |
| N3 | `SwitchToLexer` and the line fallback (user, 2026-11-12) | Switch to the **lexer-only source of the new lexer** (N1's colors), never to VSParser. |
| N4 | Limit value (user asked for the measured maxima, 2026-11-12; proposal 100, refined after the builder check as my call) | **One shared budget of 100 nesting levels across all kinds** (a level of any kind counts against the same budget), not 100 per kind: 100 of each kind mixed would exceed 1 MB in Debug (about 1.2 MB with seven separate counters). OI-127 measured maxima on a 1 MB stack, Debug / Release: IF 511 / 1,075, DO WHILE 630 / 1,561, parentheses 717 / 2,192, codeblocks 555 / 1,540, lambdas 598 / 1,631, generics 405 / 1,388, namespaces 860 / 2,186. The most expensive level (generics, Debug, about 2.6 KB) times 100 is about 260 KB, which leaves about 750 KB for the frames already on the stack (the UI thread's VS frames when `Parse()` runs from a typing command). Every VS thread that parses has 1 MB: `devenv.exe` (VS 2022 and VS 18) has a 1 MB stack reserve in its PE header, and `ModelWalker` / `XSharpLibraryManager` create their threads without a stack size. |
| N5 | Old-lexer reads outside the failure paths (user, 2026-11-12, 1a) | **In scope**: the token source before the first install at document open (F7) and the lazy whole-file materialization (F8) move to the new lexer too, so that the old lexer is unreachable with the option on, not only unused. |
| N6 | The kept model while a file keeps failing (user, 2026-11-12, 2a) | **Stays as it was** until the next successful parse: entities, blocks, line separators and regions keep the positions of the last good snapshot and may point at wrong lines after further edits. No shifting. |
| N7 | Long flat chains (my call after the builder check) | `a + b + … + z` with thousands of operands and long dotted chains are not source nesting: the parser loops over them, the call-depth budget does not see them. **Out of scope**: they stay under the OI-127 guard and N1; a new open item records them. |
| N8 | A failure while converting or applying a model (my call after the builder check) | The last good model is guaranteed only when the **parse** fails (nothing applied). A failure inside `SourceWalker.ParseDocument` / `XsParser.ApplyParseResult` (shared with the option-off path) is counted and logged as today, the colors switch to the lexer-only source, but the half-applied model is **not** rolled back (a rollback would change code the option-off path shares). |

### 1.2 Goals

- With the option on, `oldlex` and `lazylex` are 0 everywhere, the failure paths included; no `VsParser.Lex`,
  `XDocument.GetTokens`, `XDocument.LexLineAlone`, `SourceWalker.Lex` or `XsParser` call is reachable on the new path.
- Deep nesting (any depth, any mix of the nesting kinds) parses without `IdeFile.Crash` and without a quadratic slowdown.
  Long flat chains are not nesting (N7).
- A file on which the new parser crashes keeps its last good model and gets lexer-only colors (N1).

### 1.3 Non-goals

- Removing XsParser, `VsParser`, `LexerTokenSource` or the option-off path. They stay for the option-off path.
- Moving the search helpers to `XsToken` (OI-180).
- Making the new lexer itself crash-proof beyond a catch: if the new lexer throws, the version has no colors (counted).

### 1.4 Anti-goals

- **Option off changes.** Any behaviour, log line or counter change with the option off is a failure.
- **Compiler output changes.** The compiler does not use the new parser (only a comment in `XSharpPreprocessor.cs`
  names `XsTokenAdapter`); the compiler tests must stay byte-identical as in every earlier step.
- **A file without colors** after a parser bug, or a frozen file that never re-parses after a crash.
- **Non-deterministic trees**: the depth limit must not depend on the thread's stack, the build configuration or on
  whether the parse is full or incremental.

## 2. Current state (2026-11-12, head `013adcdc38`)

The old-lexer reads left on the new path, all of them safety nets:

| # | Where | Trigger | What it does today |
|---|---|---|---|
| F1 | `XSharpClassifier.FinishNewPathAsync` (`XSharpClassifier.cs:721`) | `NewParserOutcome.Fallback`: `IdeDocumentState.UpdateTo` gave a null result or `IdeFile.Crash` (an exception in the parser or adapter, `InsufficientExecutionStackException` from the OI-127 guard, `ReuseVerificationException`); the tree has no tokens (`:1125`); conversion or apply threw (`:1134`) | `ClassifyFallbackVersionAsync` (a full old lex of the version for its colors), then `ParseWithXsParser` |
| F2 | `ParseWithNewParserAsync` (`:837`) | `StayOnOldParser`: two failures in a row (`IdeDocumentState.cs:105`) | The buffer stays on XsParser until it is reopened |
| F3 | `UseSource` / `SwitchToLexer` (`:1619`, `:1638`) | An exception of the tree token source (a bug) | A full old lex of the version (`XDocument.GetTokens`), a `LexerTokenSource` with `XDocument.LexLineAlone` |
| F4 | `SeamSource` (`:1680`) | The tree source's one-line lex throws, or the effective source is the F3 replacement | `XDocument.LexLineAlone`, counted as `oldlex` |
| F5 | `SourceWalker.Parse` (`XSharpCodeModelXs/Parser/SourceWalker.prg:242`) | `TryNewParser` fails (exception or `IdeFile.Crash`): closed project files, Find All References candidates | `SourceWalker.Lex` + `XsParser`, counted as `NewParserFallbacks`, logged once per file |
| F6 | `TokenBridge.Lex` / `TreeTokenSource.WholeFile` (`TreeTokenSource.cs:447`) | The parse gives no token view (OI-219) | Throws: Find All References counts the file as failed, signature help throws out of `ComputeCurrentParameter` |

| F7 | `GetTokenSource` before the first install (`XSharpClassifier.cs:1670`) → `XDocument.OldPathTokenSource` (`XDocument.cs:453`) | A consumer asks for tokens at document open, before the first new parse is installed | Every line lexed alone with the old lexer, counted as `oldlex` (`SetOldLexCounter`) |
| F8 | `XDocument.Tokens` / `TokensPerLine` → `MaterializeTokens` (`XDocument.cs:73–92`, `XSharpClassifier.cs:504–509`) | A consumer reads the whole-file token list of a version that has none | A full old lex (`XDocument.GetTokens`), counted as `lazylex` |

F6 is not an old-lexer read, but it is the same failure path and N1 gives it a natural answer (OI-219). F7 and F8 were 0
in the last VS run (last old-lexer reads report §5.3), but they are reachable (N5).

**The parser.** `XsLanguageParser` calls `EnsureStack()` (`RuntimeHelpers.EnsureSufficientExecutionStack`) at 16 places
(OI-127); `XsIncrementalParser.ReparseInContainer` too. Deep nesting therefore ends the whole parse as `IdeFile.Crash`.
`IsAtBlockTerminator` (`XsLanguageParser.Statements.cs:72`) loops over every enclosing block for every statement, so very
deep nesting is quadratic before the guard fires (10,000 levels: 3–4 s in Debug). `XsIdeDocument.Update`
(`XsIdeDocument.cs:328`) catches every exception, drops its tree and fragments (the next update is a full parse) and returns
a result with `Crash` set.

**The new lexer.** `XsTokenAdapter.Lex(string, CSharpParseOptions)` lexes a whole file (with the preprocessor) without a
parse; `TreeTokenSource.LexText` already lexes one line with it (B6).

## 3. Approaches considered

**Depth limit (N2).**

- **A – fixed depth counter (chosen).** Deterministic; small; matches Roslyn's `_recursionDepth`. The numbers must fit the
  smallest stack the parser runs on (verified: 1 MB everywhere in VS).
- **B – catch the stack guard's exception per member.** No number, but the tree depends on the stack left on the thread
  (Debug / Release, caller depth): non-deterministic, which breaks the incremental oracle, the baseline and the tests, and the
  walkers after the parser run near the limit anyway. Rejected.
- **C – A plus B as the backstop.** Most robust, but much more work for a case that A makes practically impossible; N1
  covers it. Rejected.

**Failure behaviour (N1).** Considered: keep the XsParser fallback with the option on but uncounted (contradicts the goal,
rejected); empty model and no colors on a crash (a visible regression, rejected); the last good model plus lexer-only colors
(chosen).

## 4. Design

### 4.1 Depth limit in the parser (N2, OI-159)

- One shared depth budget in `XsLanguageParser` (N4): statement blocks, sub-expressions including parentheses, codeblocks
  and lambdas, types including generic arguments, namespaces / types as members all count against the same 100 levels.
  Where exactly a level is counted is the builder's call; the requirement is that no mix of kinds gets deeper than 100
  levels in total (checked by tests that mix kinds, see §6). Loops over flat chains are not levels (N7).
- **At the limit** the parser stops descending. Required result: the enclosing member (method, function, property, ...)
  keeps its header and its entity (name, kind, start; it ends where it ends today, at the next member boundary or its END
  line); the tokens from the limit point to the end of that member are kept in the tree as skipped tokens (full fidelity:
  the tree's text equals the source); exactly one diagnostic, at the token where the limit was hit, with its own message
  ("nesting too deep", wording the builder's call); everything after the member parses as without the deep construct. How
  much of the member's body before the limit point keeps its structure is the builder's call (the simplest correct answer
  may skip the whole body); it must be deterministic.
- Outside a member (deep namespaces or nested types at file level, deep expressions in a global or a define) the same rule
  applies to the enclosing top-level construct; the builder names each case in the plan.
- **Incremental parse equals full parse.** `XsIncrementalParser.ReparseInContainer` must start the counters at the depth of
  the container, so that an incremental reparse gives the same tree as a full parse (the existing oracle checks this; the
  plan adds deep-nesting cases to it).
- `IsAtBlockTerminator` is bounded by the limit and no longer quadratic in practice. The builder may make it cheaper but
  need not.
- `EnsureStack()` stays everywhere it is (the backstop); the OI-127 tests change from "succeeds or crashes" to "succeeds,
  with the depth diagnostic beyond the limit".
- The IDE adapter's walkers (`BlockBuilder`, `EntityBuilder`, `IdeTokenView`, `FragmentBuilder`) need no change; their
  guards stay.

### 4.2 The lexer-only source (N1 colors, N3)

A token source of one version built from the new lexer alone (`XsTokenAdapter.Lex` over the whole text, with the document's
parse options and preprocessor), implementing `IXsTokenSource` like `TreeTokenSource`, with the new lexer's one-line lex
(`TreeTokenSource.LexText`) as its line lex. It gives what a lexer can: token kinds, comments, strings, preprocessor and
excluded regions, line flags. It has no tree refinements (keyword-as-identifier decisions from the tree, UDC statements,
text blocks) — the builder lists in the plan which colors differ from a tree source and how the source marks UDC words
(the rule matcher with cached rules only, or none). Whether it is a new class or a `TreeTokenSource` over a token view built
from lexer tokens is the builder's call. With the option off it is never created or loaded (names an `XSharp.Syntax.Ide`
type only behind `NoInlining`, as `TreeTokenSource` does).

### 4.3 The editor buffer (F1–F4)

- **F1, a failed version.** In place of `ClassifyFallbackVersionAsync` + `ParseWithXsParser`: install the lexer-only source of
  that version for the colors (repaint as today), do **not** apply any model (the code model, dropdowns, regions and the
  line separators stay those of the last good version), log the cause once per buffer and count it (new counter, see 4.6).
  The kept model is not shifted to the new snapshot (N6); a failure in conversion or apply is not rolled back (N8).
  `ParseCompleted` is raised as today, so waiters do not hang; the builder checks each `ParseCompleted` consumer copes with an
  unchanged model.
- **F2, repeated failures.** `StayOnOldParser` goes away on the new path: every new version is tried again with a full parse
  (the document's tree was dropped by the crash, so the next update is full). My call: no throttle, because after N2 a crash
  is a bug and a full parse of a file costs milliseconds; the counter shows it if it ever matters.
- **F3, `SwitchToLexer`.** Switches the version to its lexer-only source (4.2), logged once as today.
- **F4, the line fallback.** `SeamSource` uses the lexer-only line lex (the new lexer) in place of `XDocument.LexLineAlone`;
  if that throws too, the line has no tokens (counted).
- **Option off: unchanged** (F1–F4 code paths of the option-off branch are not touched).

- **F7, before the first install.** With the option on (and a dialect the new parser supports), `GetTokenSource` serves the
  lexer-only source (4.2) of the requested snapshot instead of `XDocument.OldPathTokenSource`, until the first install
  replaces it. `SetOldLexCounter` stays for the option-off accounting only if still needed; the builder checks.
- **F8, the lazy whole-file list.** With the option on, `MaterializeTokens` takes its list from the bridge
  (`TokenBridge.Lex`, the same list Find All References uses; on a crash the lexer-only list of 4.5) instead of
  `XDocument.GetTokens`. The builder lists in the plan who still reads `XDocument.Tokens` / `TokensPerLine` on the new path,
  and whether the bridge's cached-only rule on the UI thread (F5 of the parent spec) applies here too.

### 4.4 The code model walker (F5)

`SourceWalker.Parse`: when `TryNewParser` fails with the option on, the file's code model entries are **not** replaced (the
DB keeps the last good entities of that file; for a file never parsed successfully: none), the fallback is counted and logged
once per file as today, and neither `SourceWalker.Lex` nor `XsParser` runs. Option off: unchanged.

### 4.5 The bridge (F6, OI-219)

`TokenBridge.Lex` / `TreeTokenSource.WholeFile`: when the parse gives no token view, the whole-file token list comes from the
lexer-only source (same list shape as today: every line, the end of file token), counted and logged once per file. Find All
References then searches the file; signature help no longer throws. OI-219 is closed by this.

### 4.6 Counters and logs

- A new counter for versions / files served by the failure path (name the builder's call, e.g. `lexonly=`), in the
  classifier's parse log line, in `TokenSeamCounters` and in the analyzer, as the earlier counters were added.
- `oldlex` and `lazylex` keep their meaning; after this step they can only be non-zero with the option off or for a dialect
  the new parser does not support (the option-off path).
- The existing test hook `XSettings.ForceNewParserFailure` (with `EnableParseLog`) forces F1 / F5; it drives the VS check of
  the failure path. The builder adds an equivalent way to force F3 / F6 in tests (not necessarily in VS).

## 5. Constraints

- Code files CRLF + UTF-8 BOM, edited with the Edit tool; docs LF, English; no xslint; no "CSharp" in new XCA identifiers.
- VS single-project builds with `/p:Platform=AnyCPU` and `-p:SolutionDir=...\src\`; ask the user before any Exp deploy.
- Never commit code or names from the external VO code bases; counts and times only.
- `schema-sample.json` and `.claude/` are never committed.

## 6. Verification ("done")

1. **Unit tests** (XSharpSyntax.Tests, LanguageService.Tests): deep nesting of each kind and mixed kinds at 99, 100, 101,
   1,000 and 10,000 levels on a 1 MB thread, Debug and Release: no crash, the diagnostic beyond the limit, the next member
   intact, time linear (10,000 levels well under today's 3–4 s); full equals incremental for edits inside and around a deep
   member; F1, F3, F4, F5 and F6 with a forced failure, F7 and F8 on the new path: no old-lexer call (the counters), the last good model kept,
   lexer-only colors.
2. **Gate and Gate 0** green; the baseline (`baseline.tsv`) unchanged on the repo corpus and both external bases (no real
   file nests 100 deep; any change is investigated).
3. **Compiler tests**: `LogBroken.Log` byte-identical, `LogFixed.Log` compile lines identical, as in earlier reports.
4. **VS, option on** (Exp, after asking for the deploy): open, typing, CompleteWord, ParameterInfo, FormatDocument, Find All
   References, plus a file with `ForceNewParserFailure` and a deeply nested file: `oldlex` / `lazylex` 0 throughout, the
   failure counted, colors present, the model of the last good version kept.
5. **VS, option off**: the same session's commands show the old path's behaviour and log lines unchanged.
6. **Report** in `docs/superpowers/specs/`, open-items updated (OI-159 and OI-219 done; new items from OI-224, among them
   the flat chains of N7), committed locally.

## 7. Left to the builder

- The depth counters' exact places and kinds (4.1), the diagnostic's wording, how much of a too-deep member keeps its
  structure.
- The form of the lexer-only source (4.2) and its UDC marking.
- Names of the counter and log fields (4.6).
- The forcing hooks for F3 / F6 in tests.

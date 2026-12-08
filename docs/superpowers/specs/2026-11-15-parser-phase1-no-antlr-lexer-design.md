# Parser Phase 1: no ANTLR lexer on the new IDE path (OI-238, OI-239) — design

Date: 2026-11-15. Branch `feature/parser-phase1-diff`. Follows OI-145 (native lexer, report
`specs/2026-11-14-parser-phase1-native-lexer-report.md`). Takes OI-238 and OI-239.

## 1. Intent

The user wants the old ANTLR lexer (`XSharpLexer`) to disappear in the long run (2026-11-15: "der alte lexer soll früher
oder später ganz verschwinden"). C# has one hand-written lexer that the compiler and the IDE share; X# is to get there in two
moves:

1. **Now, the IDE:** with the new parser on and the "native lexer" switch on, the new IDE path never creates an
   `XSharpLexer` — not for whole files, not for UDC, not for short texts.
2. **Later, the compiler:** when the compiler moves to the new Roslyn-style parser it uses the same native lexer in front of
   the same `XSharpPreprocessor` (user: "der compiler soll erst später wenn er umgestellt wird auf den neuen roslyn parser
   zugreifen"). Not part of this design.

There stays **one UDC engine**: `XSharpPreprocessor` (rule parse, match, result markers). C# has no counterpart to UDC, so
there is no model to copy; a second UDC engine was rejected (user picked approach B, §3).

### 1.1 Where `XSharpLexer` is still created on the new path (inventory, HEAD `88450d02aa`)

| Site | What it lexes |
|---|---|
| `XsTokenAdapter.LexFile` / `LexFileTokens` / `LexSlice` | today's path for every `antlr:*` route: UDC files (`antlr:udc`, 58 repo files), `#text` / `#endtext`, `antlr:ifexpr`, malformed directive shapes, include files with `#pragma options` (`antlr:pragma`), the header failure route |
| `XsHeaderCache` (stage-1 header fallback, line ~645) | the standard header when the native header evaluation fails |
| `XsUdcMatcher.Match` | each statement checked against the UDC rules (`PPMode.Match`) |
| `XsUdcRuleSets` (3 sites) | the standard header's and the file's `#command` lines into rule sets (`PPMode.RulesOnly`), short rule texts |
| `XsUdcDirectives` | a directive trivia's text |
| `SourceLexer` (`XSharpSyntax.Ide`) | trivia, excluded `#ifdef` code, line lex for the colorizer and `IdeTokenView` |
| `XsNativeKeywords` | one empty lexer per options key to read its keyword tables |
| `XSharpPreprocessor` itself | `#include` files (`new XSharpLexer`, line ~2064) and `_lexer.ReclassifyTokens` / `_lexer.HasPPIfdefs` |

Out of the inventory: `XsOracle` and the parity tools (test-side reference, they keep ANTLR on purpose), the old path
(new parser off: `XSharp.VsParser`, `XsParser`), and every use of the token-kind constants (`XSharpLexer.ID`, …): constants
create no lexer and stay.

**Scope: only the `XSharpLexer` of `XSharp.CodeAnalysis`** (user, 2026-11-15: "nur ersteres"). `XSharp.VSParser.dll` is built
from the same sources with `VSPARSER` defined; its `XSharpLexer` / `XSharpToken` are separate types, and several
LanguageService / code-model sites still use it with the new parser on: `IdeModelConverter.prg` ~194 (one lexer per local
expression during the walk), `ReferenceDocumentSource.cs` ~106 (Find All References), `XDocument.cs` ~531 (snippets /
`GetTokens`), `CodeDomProvider\XSharpCodeParser.cs` ~101 (designers, a full parse), `XFormattingRule.prg` ~448,
`XLiterals.prg` ~34, and `SyntheticTokens.cs` / `XCompletionList.cs` (VSParser token factory / keyword lookup). They are a
**separate follow-up step with its own design** (new open item), not part of this work.

### 1.2 Goals

- G1 **No `XSharpLexer` instance on the new path with the switch on.** Every site of §1.1 except the test-side ones gets its
  tokens from the native lexer. A process-wide counter of `XSharpLexer` constructions made by the new path (and by the
  preprocessor on its behalf) is logged as `antlrlex=` next to `lexnative=` / `lexantlr=`; with the switch on it is 0 in a
  whole VS session on base A, base B and the repo solution (open, typing, colors, dropdowns, quick info, completion,
  parameter info, Find All References, cold walk).
- G2 **One UDC engine.** `XSharpPreprocessor` keeps doing every UDC step; it receives native tokens (as `XSharpToken`
  objects) instead of ANTLR-lexed ones.
- G3 **Parity.** Token for token identical to today's path (the OI-145 parity gate, `--lex-parity`), and identical UDC
  results (rule sets, match marks, `XsUdcMatch` lists), on the fixtures, the repo corpus (all dialects) and both external
  bases — with the one deliberate exception of G4.
- G4 **Better than today for broken directives** (user, 2026-11-15: "besser als heute", "fehler"). Today a directive the
  preprocessor throws on (a bare active `#line`, `#line n "file"`, a malformed `#pragma warnings (` shape, and on .NET
  Framework only an include path with invalid characters — `Path.IsPathRooted` outside the try, `XSharpPreprocessor.cs`
  ~1940) makes the whole file lose its preprocessing: no excluded code, no includes, no header, no `#pragma options`, only a
  trace warning. On the new path only that line is dropped (its tokens become preprocessor-line trivia, it has no effect) and
  the rest of the file is evaluated normally; the line gets an error diagnostic (a squiggle) from the new parser's
  diagnostic list with a short text. An include that is not found or cannot be read does not throw today (the preprocessor
  records `ERR_PreProcessorError`, which the IDE discards); it gets the same squiggle on its `#include` line, with no other
  change. The parity gate treats exactly these classes as an expected difference (its own cause, its own fixtures and
  tests); any other difference still fails.
- G4 scope *(my calls)*: a broken line in an **inactive** branch is neutralized silently (no squiggle; excluded code has no
  diagnostics elsewhere either). A broken line inside an **include file** is neutralized in that file and reported on the
  `#include` line of the document ("include file has an invalid directive at line n"). A broken line in the **standard
  header** is neutralized; there is no document line, so it is traced only (the header no longer fails as a whole). On the
  `native:pp` route includes are covered from stage 2 on (in stage 1 the preprocessor still lexes them itself).
- G5 **Compiler unchanged.** The preprocessor change of §4.3 is additive; without the new hook the compiler runs exactly as
  today. Proof as in OI-145: the compiler test run (`RunCompilertests`) before/after, `LogBroken.Log` byte-identical and the
  `LogFixed.Log` result lines identical.
- G6 **No slowdown.** Gate 0, the VS replay and the G5 figures of OI-145 do not get worse; the 58 UDC files of the repo
  corpus and the UDC rule match are measured switch on vs. off (they should gain; the size is not a goal).

### 1.3 Non-goals

- The compiler switch to the native lexer (later, with the compiler's move to the new parser).
- Removing `XSharpLexer` from the assembly, the token-kind constants or the ANTLR runtime reference.
- An incremental relex that reuses unchanged tokens (a Roslyn "blender"); a later step.
- The old path (new parser off) and the switch-off path: unchanged, still ANTLR. The switch stays the fallback and the
  comparison until the compiler moves.
- The test-side ANTLR reference (`XsOracle`, `--lex-parity`'s today's side): stays.

### 1.4 Anti-goals

- Any change in compiler output, or a compiler behaviour change hidden behind the hook's default.
- A second copy of UDC logic (rule parse, match, result markers) in `XSharpSyntax`.
- A token or UDC difference between the paths that the gate does not catch, other than the G4 class.
- A broken directive that still silently disables the whole file on the new path.

## 2. Constraints

- Ruling R1 of OI-145 is widened for this work: besides `XSharpCodeAnalysis\XSharpSyntax\`, `XSharpSyntax.Ide`, the
  LanguageService / code model files and the test / bench projects, **`XSharpPreprocessor` (and, if needed, `XSharpLexerCode`
  for a static keyword-table builder) may get the additive hook of §4.3** (user picked approach B, 2026-11-15). No other
  compiler file changes. Like OI-216, the hook needs the upstream developers' sign-off before a merge to dev (a merge
  prerequisite, recorded as an open item).
- Same house rules as OI-145: CRLF + UTF-8 BOM code files, LF docs in English, no "CSharp" in new XCA identifiers, no names,
  paths or code of the external code bases in the repo, VS builds with `-p:Platform=AnyCPU -p:SolutionDir=…\src\`.
- The switch semantics of OI-145 stay: one "native lexer" switch, default on, fixed per session, only with the new parser on.

## 3. Approaches (user picked B, 2026-11-15)

- **A — native tokens into the unchanged preprocessor.** No compiler edit; the preprocessor gets an empty `XSharpLexer` object
  that lexes nothing. But the preprocessor still lexes `#include` files (and the standard header for the rule sets) with
  ANTLR, and an `XSharpLexer` keeps existing. Meets G2, misses G1. Rejected as the end state; its parts are stage 1 of B.
- **B — A plus a small additive hook in `XSharpPreprocessor`** (chosen). The caller can supply include-file tokens and the
  services the preprocessor takes from its lexer today (`HasPPIfdefs`, `ReclassifyTokens`, the token source for
  `XSharpListTokenSource`). Without the hook the preprocessor behaves as today. Meets G1 and G2; costs a few compiler lines
  and an upstream sign-off; the compiler needs the same hook when it moves.
- **C — a native UDC engine.** No compiler edit, ANTLR fully gone, but a second copy of the rule parse and match logic:
  large effort and a high drift risk; contradicts "one UDC engine". Rejected.

## 4. Design (decided parts)

### 4.1 Native `XSharpToken` producer

The native lexer's arrays (`XsNativeTokens`) already hold kind, position, width and channel of every token, from which
`XsGreenBuilder` writes green tokens. A second consumer of the same arrays writes `XSharpToken` objects (type, channel, text,
start / stop index, line, column, source name, token index) identical to what `XSharpLexer` + `XSharpTokenFactory` produce for
the same text and options — the input the preprocessor, the matcher and the rule-set builder expect. Every token needs a token
source whose `SourceName` is the file name (include resolution reads `Path.GetDirectoryName(token.SourceName)`, line ~1927;
the duplicate-define check reads `TokenSource.SourceName`, line ~1667); the parity check compares it too. Parity check: the
`XSharpToken` list of both lexers compared field by field on the parity corpora (a new mode of `--lex-parity` or a unit-test
theory over the fixtures; the builder chooses).

### 4.2 Stage 1 — everything without a compiler edit

- `antlr:*` routes become **native tokens + today's preprocessor run** (a new route name, e.g. `native:pp`): the file is lexed
  natively into `XSharpToken`s and `XSharpPreprocessor` runs over them exactly as `XsTokenAdapter.MarkInactiveTokens` runs it
  today, with an empty `XSharpLexer` object as long as the hook of §4.3 does not exist. Covers UDC files, `#text`,
  `antlr:ifexpr`, `antlr:pragma` and the header failure route.
- `XsUdcMatcher`, `XsUdcRuleSets`, `XsUdcDirectives`: statement / rule texts lexed natively into `XSharpToken`s.
- `SourceLexer` and `IdeTokenView`'s line lex: native lexer over the text slice (the tokens they need, not green trivia).
- G4 behaviour for broken directives on the native conditionals path (`XsNativeConditionals`, `XsNativeIncludes`, header
  evaluation) and on the `native:pp` route (the broken line is neutralized before the preprocessor sees it, so it cannot
  throw).
- The other `antlr:*` routes the code produces (`antlr:directive`, `antlr:include`, `antlr:includetext`, `antlr:volatile`,
  `antlr:headerpragma`) also become `native:pp`.
- `antlr:failure` (the native lexer itself threw) gets **no ANTLR safety net** *(my call, following the user's OI-219
  decision "no old-lexer fallback")*: the failure is traced and counted, and the new path reacts as OI-219 defined it (a
  failed version keeps the last good model, lexer-only colors). The parity gate keeps `nativeFailures` at 0.
- `antlrlex=` counter and log field *(my call)*: attributed, not process-wide — every site of §1.1 that still creates an
  `XSharpLexer` on the new path counts at the call site in `XSharpSyntax` / `XSharpSyntax.Ide`; no counter
  goes into `XSharpLexer`. The preprocessor's include lexing cannot be counted without a compiler edit in stage 1: it is
  reported as the include-cache miss count of new-path preprocessor runs, and in stage 2 the hook makes it impossible by
  construction (a test asserts the hooked include path never constructs a lexer).
- After stage 1 the remaining `XSharpLexer` constructions are the preprocessor's include lexing, its empty lexer object and
  `XsNativeKeywords`' table source; `antlrlex=` shows them.

### 4.3 Stage 2 — the preprocessor hook

- In `XSharpPreprocessor`, an optional, additive way for the caller to supply: the tokens of an include file (by resolved
  name and text) together with what the include path reads from its lexer today (`MustBeProcessed`, line ~2088, stored in
  `PPIncludeFile`; `LexErrors`, line ~2071), `HasPPIfdefs`, `ReclassifyTokens`, and the token source used for
  `XSharpListTokenSource`. Note: an empty lexer object has `HasPPIfdefs == false`; today this only matters outside
  `ParseLevel.Complete`, which the IDE always uses (lines ~358, ~2104) — the hook supplies the real value. Default
  (no hook): today's code path, unchanged. The exact shape (an interface, a delegate set, a constructor overload) is the
  builder's choice; it must be the shape the compiler can use later.
- The keyword tables `ReclassifyTokens` and `XsNativeKeywords` need come from a source that creates no lexer: a static table
  builder exposed by `XSharpLexerCode` (preferred: no copy), or a native copy guarded by a test that compares it with the
  lexer's tables for every dialect and option set. Builder's choice with that guard.
- With the hook in place the new path passes its native producer; `antlrlex=` is 0 (G1).

### 4.4 Diagnostics for broken directives (G4)

- One diagnostic code per broken-directive class (bare `#line`, `#line` with a file name, malformed `#pragma warnings`,
  invalid / unreadable include), reported at the directive line through the new parser's existing diagnostic list (as XS9002
  is today) so the editor squiggles it. Texts are short and in English, like the other parser diagnostics. Whether a code
  reuses a compiler error number or gets a new XS9xxx number is the builder's choice; record it.
- Behaviour of the dropped line: no effect at all (a dropped `#include` includes nothing, a dropped `#line` changes nothing, a
  dropped `#pragma warnings` changes nothing); the line stays visible as preprocessor-line trivia.

## 5. Verification

- Syntax and LS suites green; new tests per site of §1.1 and per G4 class.
- `--lex-parity` 0 differences (G4 class excepted, counted separately) and identical UDC results on fixtures, repo corpus (all
  dialects, default and `--nostddefs`), base A and base B; the `XSharpToken` field parity of §4.1.
- Diff gate, `baseline.tsv`, skim gate, Gate 0 unchanged; compiler check (G5); VS 2019 LanguageService compile.
- G6 figures: G5 of OI-145 re-run, plus the 58 UDC files and the rule-match time switch on vs. off.
- VS check in Exp on base A, base B and the repo solution (deploy pre-approved by the user for the OI-145 VS checks; ask
  again for this work): `antlrlex=0` in every log line with the switch on, the G4 squiggle on a fixture with each broken
  class, everything else identical on/off.

## 6. Left to the builder

- The data layout of the `XSharpToken` producer and whether it shares a pass with the green builder.
- The hook's shape (§4.3), the keyword-table source (§4.3), the route name for native tokens + preprocessor, and the
  diagnostic numbers (§4.4) — each recorded in the plan.
- Stage boundaries inside stage 1 (task cut), as long as each task ends green on the parity gate.

## 7. Open items to file

- The hook in `XSharpPreprocessor` needs upstream sign-off before a merge to dev (merge prerequisite, like OI-216).
- The `XSharp.VSParser` lexer sites of §1.1 (scope note): a follow-up step with its own design; the per-expression lexer of
  `IdeModelConverter` during the walk is the one with a measurable cost.
- `antlrlex=` counts only `XSharp.CodeAnalysis` lexers; VSParser lexers are not counted in this step.
- The compiler's own behaviour on the G4 shapes (it throws too) is not changed here; a later item when the compiler moves.

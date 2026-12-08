# Phase 1, IDE Integration, Increment 1: the New Parser behind `SourceWalker` (opt-in, Core/VO)

| | |
|---|---|
| **Status** | Approved (user, 2026-10-26) |
| **Date** | 2026-10-26 |
| **Parent spec** | `2026-10-09-roslyn-style-parser-design.md` §6 Phase 1 (build items, Gate 1) |
| **Basis** | Hand-over note of 2026-10-25 (state after the perf step and OI-119 to OI-123); perf-step report `2026-10-22-parser-phase1-perf-step-report.md` §9–§10; user decision OI-116 (2026-10-25) |
| **Open items taken** | OI-033 (increment 1), OI-110 (Gate 1 criterion 2), OI-003 (decided here), OI-114 (remark on broken documents, measured through the adapter time) |
| **Open items created** | OI-124 (colorization increment), OI-125 (incremental adapter, conditional) |
| **Branch** | local `feature/parser-phase1-diff` (head `9ef5bd8c42`, rebased on `origin/dev` `177df4c598`, not pushed) |
| **Kind** | One increment, one implementation plan |

## 1. Goal

Make the Roslyn-style parser usable in Visual Studio as an **opt-in** replacement for `XsParser.prg`, for the Core and VO
dialects, and measure Gate 1 criteria 1 and 2 on it. `XsParser` stays the default. Every consumer of the code model
switches together, so the editor, the background walker, the `.xsdb` database and completion all see one parser.

Gate 1 (parent spec §6) and how this increment covers it:

| Criterion | Covered here |
|---|---|
| 1. Entity / block / local lists equal `XsParser`'s on the full corpus; every difference reviewed and allowlisted | Yes: repo corpus (existing gate), two external VO code bases, and a new seam check through the real `SourceWalker` (§6.1) |
| 2. Gate 0 performance targets met in the real editor | Yes: measured in VS 2022 (§6.2) |
| 3. One release cycle as opt-in | No: needs a push and a release (OI-001, OI-002, OI-012, OI-014) |

### 1.1 Decisions (user, 2026-10-26)

| ID | Question | Decision |
|---|---|---|
| I1 | What the first increment covers | **Swap at the seam.** The new parser plus a converter deliver the same `XSourceEntity` / `XSourceBlock` / local lists inside `SourceWalker`; all consumers switch together. Open buffers keep an incremental tree; the walker parses in full. Outlining and keyword matching run on the new tree through those lists; colorization stays on the old lexer. |
| I2 | API boundary (OI-003) | **Public facade in `XSharp.Syntax.Ide`.** `XSharp.Syntax` stays internal; no `InternalsVisibleTo` for VS assemblies; no `XSharp.CodeAnalysis` types in VS code. The converter lives in the code model (X#). |
| I3 | Where the tree of an open buffer is updated | **In the existing `XSharpClassifier.ParseAsync`**, with the changes collected since the tree's snapshot, serialized per buffer. Trigger, lexing and colorization unchanged. |
| I4 | The VS option | **Global, effective from the next start.** The `.xsdb` records which parser wrote it; a mismatch rewalks the solution. A file the new parser fails on falls back to `XsParser`. |
| I5 | Dialects | **Core and VO now.** Other dialects always use `XsParser`. The dialect sub-project (OI-100 to OI-102) is a precondition for making the new parser the default, not for the opt-in. |
| I6 | What criterion 2 requires | (a) reparse p95 under 10 ms including GC pauses inside it, (b) full parse in the walker at least as fast as lex + `XsParser`, (c) the whole new `ParseAsync` step not slower than the old one at p95. |
| I7 | External VO code bases in criterion 1 | **A hard extra condition**: 0 unattributed mismatches, 0 Unsupported, 0 crashes; evidence kept outside the repo. |

Consequence of I1, stated and not asked: colorization does not use the new tree, so this increment does not need the
verified UDC marking (OI-030); D2 (a+) suffices. OI-030, OI-031 and OI-034 move to the colorization increment (OI-124).

## 2. Current state (2026-10-26)

Paths below are relative to `src/VisualStudio/` unless they start with `Compiler/` (= `src/Compiler/src/Compiler/`).

- **One construction point.** `XsParser` is constructed only in `XSharpCodeModelXs/Parser/SourceWalker.prg`
  (`ParseTokens`), with the full token list from `VsParser.Lex`. It reads `EntityList`, `BlockList` and `Locals`.
  `XsParser.Parse(tokens, …)` also has side effects: it sets `XFile.CommentTasks`, and without locals it calls
  `XFile.SetTypes`, `XFile.SaveToDatabase` (when `SaveToDisk`) and `XFile.NotifyClients`.
- **Entry points into `SourceWalker`:** `Parse(cSource, lLocals)`, `Parse(lLocals)` (from disk), `ParseBlocks(tokens)`,
  and `ParseLocals(source, xmember)` (wraps the member text in the file's PP entities and a class header/footer).
- **Callers:**
  - editor buffer: `LanguageService/Classifier/XSharpClassifier.cs` (`ParseAsync` → `ParseBlocks`)
  - background walker: `XSharpCodeModelXs/Parser/ModelWalker.prg` (`FileWalk`, `Parallel.ForEach` at 3/4 of the cores)
  - `XFile.ParseContents` / `XFile.Parse`
  - completion and lookup locals: `LanguageService/Completion/CompletionHelpers.cs` `GetLocals`
  - DB source snippets: `XProject.prg` `GetGlobalMembers`, `GetType`, `GetExtensionMethodsPerFile`;
    `XDbResultHelpers.prg` `BuildFullTypesInFile`, `BuildFullFuncsInFile`
  - `Commands/GotoDefinition.cs`
- **Editor pipeline:**
  - `Buffer_Changed` → `StartOnIdle` → `LexAsync`. This lexes the whole snapshot on the UI thread at idle priority and
    builds `XDocument` (tokens, colorization, identifiers).
  - Then `ParseAsync` → `ParseBlocks(xDocument.Tokens)`. It aborts if the snapshot moved.
  - Then `RegisterEntityBoundaries`, `BuildRegionTags` and `XSharpOutliningTagger.Update`.
  - Keyword matching reads `XDocument.Blocks` / `Entities`; the navigation bar reads `XFile.EntityList` after
    `ContentsChanged`.
  - Brace matching and colorization are lexer-based.
- **Tokens in the model:** `XSourceBlock` and `XBlockChild` hold a VSParser `IToken`; `XSourceEntity.BlockTokens` is an
  `IList<IToken>`.
- **Settings:**
  - Statics in `XSettings.prg` / `XEditorSettings.prg`.
  - Option pages under `LanguageService/Options`, persisted as JSON in `%APPDATA%\XSharp\EditorSettings.json`, loaded
    at package init by `XSharpLanguagePackage.GetIntellisenseSettings`.
  - No option selects a parser today; `USEANTLR` is a compile-time define.
- **Assemblies:**
  - `CodeModel.xsproj` (net472) and `LanguageService2022.csproj` (net48) reference `XSharp.VSParser` only.
  - `Debugger2022.csproj` already references and ships `XSharp.CodeAnalysis.dll` (`$(VsExternalDir)`).
  - `XSharp.VSParser` and `XSharp.CodeAnalysis` define the same type names (`LanguageService.CodeAnalysis.XSharp.SyntaxParser.*`).
- **New parser:**
  - `XSharp.Syntax` (in `XSharp.CodeAnalysis`, netstandard2.0 / net9.0) is internal, with IVT for `XSharp.VSParser`,
    `.Ide`, `.Tests` and `.Bench`.
  - `XSharp.Syntax.Ide` exposes `XsIdeAdapter.Build(string text, string path, IdeOptions)` → `IdeFile`.
  - `Build(XsSyntaxTree, IdeOptions)` is internal.
  - `ParseOptionsFor` builds options from the dialect name only: the standard header is included, and there are no
    include paths, no defines and no NoStdDef.
  - `XSharp.Syntax.Ide` has a package reference to `System.Text.Json`.
- **Diff bridge:** `Compiler/XSharpSyntax.Bench/XsParserBaseline/IdeJsonWriter.prg` maps the old lists to the
  `IdeFile` schema (`ide-schema.md`). Nothing maps the other way.
- **Not measured:** the cost of `XsIdeAdapter.Build` per update. It walks the whole tree, and `Unsupported` calls
  `GetParseDiagnostics` on every tree.

## 3. Architecture

```
                     XSettings.UseNewParser (read at package start)
                                   │
 ParseAsync ─┐                     ▼
 ModelWalker ├──► SourceWalker ──► new path? (option on AND XsIdeDocument.Supports(dialect))
 ParseLocals │        │              │ no                          │ yes
 DB snippets │        │              ▼                             ▼
 GotoDef    ─┘        │          XsParser (unchanged)        XsIdeDocument (XSharp.Syntax.Ide, public)
                      │              │                        Parse / Update → IdeFile
                      │              │                             │
                      │              │                        IdeModelConverter.prg (code model)
                      │              ▼                             ▼
                      └────► ApplyParseResult (shared side effects: CommentTasks, SetTypes,
                                 SaveToDatabase, NotifyClients) → consumers unchanged
```

### 3.1 Facade `XsIdeDocument` (`XSharp.Syntax.Ide`, public)

- `static XsIdeDocument Parse(string text, IdeParseOptions options)`: a full parse.
- `IdeFile Update(IReadOnlyList<IdeTextChange> changes)`:
  - applies the changes in order to the document's `SourceText` (`SourceText.WithChanges`), then calls
    `XsSyntaxTree.WithChangedText` once, so the blender sees the real change ranges;
  - returns the new `IdeFile`.
  - `IdeTextChange` = old start, old length, new text, relative to the text after the previous change.
- `IdeFile Current`: the model of the current tree.
- `static bool Supports(string dialect)`: true for Core and VO.
- `IdeParseOptions`: the dialect, the project's option values (the same string list `VsParser` gets today, mapped with
  `XSharpParseOptions.FromVsValues`), the source path, and the `Blocks` / `Locals` switches.
  - This replaces `ParseOptionsFor`'s dialect-only options for the VS path.
  - The diff runner keeps its own options (§6.1).
- *Amended with the plan (ruling R-1):* `Parse`, `Update` and `Current` return an `IdeParseResult` that holds:
  - the `IdeFile`;
  - the include files;
  - the comments (for the comment tasks);
  - the stats.

  `XsParser` hands `XFile.SetTypes` usings, a type list and comment tasks, which the JSON contract does not carry. The
  converter rebuilds the usings and the type list from the entities.
- `IdeParseResult.Stats`, filled by `Parse` and `Update`; criterion 2 is measured with these fields:
  - reparse ms
  - adapter ms
  - full or incremental (`LastParseWasIncremental`)
  - gen0/gen1/gen2 collection counts inside the reparse

  `IdeParseResult` is not part of the JSON contract (`ide-schema.md`); `IdeFile` is unchanged.
- **Not exposed:** `XSharp.Syntax` stays internal, and no public member of the facade uses an `XSharp.CodeAnalysis` type.
- **Not thread-safe per instance.** Different instances may be used in parallel; the static caches they share must be
  thread-safe (§5.2).

### 3.2 Converter `IdeModelConverter.prg` (`XSharpCodeModelXs/Parser`)

- The inverse of `IdeJsonWriter.prg`: `IdeFile` → the `XSourceEntity` list, the `XSourceBlock` list and the locals, as
  `XsParser` delivers them for the same `XFile`.
- Tokens the model needs are synthesized as VSParser tokens from the `IdeToken` / `IdeSpan` data:
  - `XSourceBlock.Token`
  - `XBlockChild.Token`
  - `XSourceEntity.BlockTokens`
  - each with type, text, start, stop, line and column.
- Lossless with respect to everything `IdeJsonWriter` reads; the seam check (§6.1) proves it.

### 3.3 Switch in `SourceWalker`

- Every entry point decides once per call: new path if `XSettings.UseNewParser` and `XsIdeDocument.Supports(dialect)`;
  otherwise `XsParser` as today.
- The side effects of `XsParser.Parse` move into one shared routine, `ApplyParseResult`, called by both paths, with the
  same conditions as today.
- The new path needs text, not tokens:
  - `Parse(cSource)` and `Parse()` already have it.
  - `ParseLocals` builds its wrapped text as today and parses that.
  - `ParseBlocks` gets an overload that takes the buffer's `XsIdeDocument` result instead of the token list.
- The project's option values come from the same place `Lex` gets them (`Project.ParseOptions`).

### 3.4 Editor path (`XSharpClassifier.ParseAsync`)

- One `XsIdeDocument` per buffer in `buffer.Properties`, together with the `ITextSnapshot` its tree belongs to.
- With the option on, `ParseAsync` works as follows:
  1. Take the per-buffer `SemaphoreSlim`.
  2. If there is no document, call `Parse(snapshot text)`.
  3. Otherwise collect the changes of the version chain from the document's snapshot to the current one
     (`ITextVersion.Changes`), convert them to `IdeTextChange`s, and call `Update`.
  4. If the document's snapshot is not on the buffer's version chain, parse in full.
  5. Hand the `IdeFile` to the converter and `ApplyParseResult`.
  6. Continue as today with `RegisterEntityBoundaries`, `BuildRegionTags` and the outlining update.
- If the snapshot moved during the update, the next idle run catches up from the document's new snapshot instead of
  discarding the work.
- The conversion of the version chain into `IdeTextChange`s is a pure function, testable outside VS.
- Lexing, colorization and `XDocument.Tokens` are unchanged.

### 3.5 Option, database marker and fallback

- **The option:**
  - A checkbox "Use new X# parser (preview)" on the Intellisense options page, persisted in `EditorSettings.json`.
  - Copied into the static `XSettings.UseNewParser` at package init and **fixed for the session**; a change shows
    "takes effect after restart".
- **The database marker:**
  - The `.xsdb` records the parser that wrote it, in a settings row (the plan picks the table).
  - On solution load a different value marks every file as changed, so the walker rewalks the solution once, and the
    new value is stored.
- **The dialect switch:** Core and VO files take the new path; files of other dialects always take `XsParser`.
- **Fallback per call:** if the facade throws or `IdeFile.Crash` is set:
  - the call is repeated with `XsParser`;
  - one log entry is written per file and session, with the path and the exception;
  - a session counter is incremented.
  In the editor the document is dropped and the next update parses in full. If that throws too, the buffer stays on
  `XsParser` until it is reopened.
- **`IdeFile.Unsupported`** is not an error. The entities are used, and the count is logged when the parse log is on.

### 3.6 Packaging

- The VSIX (`ProjectPackage2022`) contains `XSharp.Syntax.Ide.dll`. The code model gets a reference to it.
- `XSharp.CodeAnalysis.dll` is already shipped; it has to come from the same build as `XSharp.Syntax.Ide.dll`.
- On first use the facade logs the path and the version of the loaded `XSharp.CodeAnalysis` (memory
  `xsharp-gac-assemblies`: a stale copy has caused type-load failures before).
- `System.Text.Json` must not become a run-time dependency inside VS. If `XSharp.Syntax.Ide` needs it only for
  `IdeJson` reading, that part moves to a test or diff-only location. The plan checks this first.
- The code model must compile against `XSharp.Syntax.Ide` without an `XSharp.CodeAnalysis` type clash with
  `XSharp.VSParser`. The plan checks this first; the fallback is an extern alias on the `XSharp.CodeAnalysis` reference.

## 4. Data flow per consumer (option on, Core/VO)

| Consumer | Today | New |
|---|---|---|
| Open buffer (`ParseAsync`) | `ParseBlocks(tokens)`, full | `XsIdeDocument.Parse` once, then `Update(changes)` |
| Background walker (`FileWalk`) | `Parse(FALSE)` from disk | `XsIdeDocument.Parse` in full, document dropped; converter; `ApplyParseResult` → `.xsdb` |
| Completion / lookup locals (`ParseLocals`) | wrapped member text, locals on | same wrapping, full parse with `Locals`; deliberately not the buffer tree (parity 1:1) |
| DB snippets (`XProject`, `XDbResultHelpers`) | `Parse(sourceString)`, entities only | full parse, entities only |
| `GotoDefinition`, `XFile.ParseContents` / `Parse` | `Parse(FALSE)` | as the walker |

Memory: one tree per open buffer, about 742 KB per 1,000 lines (perf-step report §9); it is released with the buffer's
properties. The walker keeps no trees.

## 5. Error handling and concurrency

### 5.1 Error handling

- The fallback of §3.5 covers exceptions and crashes. The fallback is not silent: it is logged and counted, and the
  counts go into the Gate 1 report.
- Deep nesting:
  - The tree walks are iterative since OI-123.
  - The recursive descent parser itself runs on the walker's threads, the thread pool and the UI thread. A test parses
    deeply nested code on a 1 MB stack (§7).
- Updates are not cancellable; the incremental path is short (reparse p95 3–4 ms in the bench). Full parses of large
  files run only off the UI thread, as `XsParser` does today.

### 5.2 Concurrency

- Per buffer, the `SemaphoreSlim` of §3.4 serializes the access to its `XsIdeDocument`.
- The walker parses different files in parallel. The static caches have to be safe for that:
  - `XsCommandWords` header cache
  - `s_standardHeaderWords`
  - the token adapter's caches
  - any other static state reached by `ParseText` / `WithChangedText` / `Build`
  The plan reviews each one, and a test checks that parallel and sequential parses of the corpus give the same models.
  The diff runner has probably exercised them only sequentially.

## 6. Verification

### 6.1 Criterion 1: equal lists

1. **Repo corpus:**
   - The existing gate run of `XSharpSyntax.Diff` is unchanged: PASS as today, every mismatch attributed or allowlisted,
     in-scope Unsupported 0, oracle V 0.
2. **External VO code bases** (memory `external-vo-codebases-oracle`, 46,492 and 4,154 files):
   - The diff runner gets `--corpus-root <path>` and `--out <path outside the repo>`.
   - It reads per-project parse options from the `.xsproj`: `Dialect`, `NoStandardDefs`, `DefineConstants` and
     `IncludePaths`, the same on both sides. The XsParser side receives them through `XsParserBaseline`.
   - Condition:
     - 0 unattributed mismatches: every mismatch is an `xsparser:*` cause or reviewed and allowlisted as a fix of the
       new parser;
     - 0 Unsupported;
     - 0 crashes.
   - The allowlist and evidence for these runs stay outside the repo. The Gate 1 report states counts and synthetic
     examples only, with no file names and no code.
3. **Seam check** (new): `XsParserBaseline` gets a mode `--seam`.
   - For each file it runs the real `SourceWalker` twice, with `UseNewParser` off and on, and writes both results
     through `IdeJsonWriter`.
   - Conditions:
     - (a) With the option on, the output is byte-identical to `IdeJson.Write` of the new `IdeFile` for the same text and
       options. This proves the converter lossless.
     - (b) The difference between off and on contains only the mismatches the diff runner reports for that file.
     - (c) For every method and function, `ParseLocals` with the member wrapping gives the same locals on both paths,
       modulo allowlisted causes. The gate does not cover this path today.
   - Runs over the repo corpus and both external code bases.

### 6.2 Criterion 2: performance in VS 2022

The edit model is the **insert-undo chain** (OI-116): type one character at a position, then delete it, so the text stays
valid.

- **Replay command:**
  - A hidden command "X#: Replay keystroke chain", available only when the parse log is on.
  - It applies 5,000 insert-undo pairs to the active document. Positions come from the bench's generator and seed, so
    the edits match `newParserChained`.
  - After each edit it waits until `ParseAsync` has finished for that version.
- **Document:** the bench's 10,000-line `concat-vo` text, in a VO project of the experimental instance.
- **Log fields per update**, in the intellisense log:
  - version
  - insert or undo
  - reparse ms, adapter ms, converter ms, `ApplyParseResult` ms (`SetTypes` + DB)
  - gen0/gen1/gen2 collections inside the reparse
  - full or incremental
  With the option off, the same run logs the `XsParser` step (`ParseBlocks` including `ApplyParseResult`).
- **Analysis:** `XSharp.Syntax.Bench --analyze-vs-log <log>` writes p50, p95, the GC edits and the verdict for the three
  parts of criterion 2.
- **(a) Reparse:**
  - The p95 of the reparse time of the timed inserts is under 10 ms, GC pauses inside the reparse included.
  - Only the inserts count; the undo edits are excluded, as in the bench field `newParserChained`.
  - net48 has no pause-duration API, so the GC cost is read, as in the bench, from the reparse time of edits that saw a
    collection.
  - One replay run is also recorded with PerfView (ETW, GCStats) as a cross-check of the pause durations. VS runs with
    concurrent GC.
- **(b) Full parse:**
  - A cold walk of one external VO solution with each option setting. The rewalk is forced by the database marker.
  - Per file: new parse + adapter + converter against lex + `XsParser`.
  - Condition: the new sum and the new median are not higher.
- **(c) Whole step:** the p95 of the new `ParseAsync` step (reparse + adapter + converter + `ApplyParseResult`) is not
  higher than the p95 of the old step on the same replay.
- **Machine state:**
  - `devenv` runs pinned to the P-cores, without EcoQoS (memory `ecore-throttling-benchmarks`).
  - The affinity, the build configuration and the loaded assembly paths are recorded in the report.
- Before the VS run, the bench gets the adapter time per update on the same chain (`Build` after `WithChangedText`). This
  is an early warning for (c) and for OI-125.

### 6.3 Gate 1 report

One report, `specs/<date>-parser-phase1-ide-integration-report.md`, with:
- the criterion 1 results (repo, external counts, seam);
- the criterion 2 numbers and verdicts;
- the fallback and Unsupported counts of the runs;
- the manual checklist of §7.

Evidence goes under `phase1-evidence/ide/`, scrubbed of user paths and without external code.

## 7. Tests

- **`XSharpSyntax.Tests`, facade:**
  - `Update` after random edit sequences on corpus samples gives the same `IdeFile` JSON as a fresh `Parse` of the
    resulting text.
  - Option mapping: `FromVsValues`, NoStdDef, defines, include paths.
  - `Supports`.
  - `Stats` filled.
  - Parallel corpus parse equals sequential (§5.2).
  - Deep nesting on a 1 MB thread.
- **Version chain conversion:** unit tests of the pure function of §3.4, with multi-change versions, inserts, deletes
  and replacements.
- **Converter:** covered by the seam check (§6.1), plus a handful of fixture files in `--seam` with blocks, entity block
  tokens and locals.
- **Manual checklist in the experimental instance**, with the option on, recorded in the report:
  - outlining
  - keyword matching
  - navigation bar
  - completion locals
  - GotoDefinition
  - rewalk on a parser change
  - fallback on a forced crash (test hook, active only with the parse log on)
  - a FoxPro file stays on `XsParser`
- **Existing:** the full `XSharpSyntax` suite and the gate run stay green. The VS integration builds for VS 2022, and
  the VS 2019 build still compiles.

## 8. Scope

**In scope:**
- the facade and its tests
- the converter
- the `SourceWalker` switch and `ApplyParseResult`
- the editor path
- the option, the database marker and the fallback
- packaging
- the diff runner options and the external corpus mode
- `--seam`
- the replay command, the log fields and `--analyze-vs-log`
- the Gate 1 report for criteria 1 and 2

**Out of scope:**
- **Colorization from the tree** → OI-124, which takes OI-030, OI-031 and OI-034.
- **FoxPro, XBase++, Harbour** → the dialect sub-project (OI-100 to OI-102). It is a precondition for the default switch.
- **An incremental adapter** → OI-125. It is needed only if criterion 2 (c) fails or the adapter time dominates the step.
- Criterion 3 and everything toward a push (OI-001, OI-002, OI-012, OI-014).
- Removing `XsParser.prg` / `SourceWalkerAntlr.prg`.
- Completion or QuickInfo changes beyond the locals path.
- Testing in VS 2019: the shared code must compile there, nothing more.

**Size:** roughly 6–10 weeks; the plan refines it.

## 9. Risks

| Risk | Counter-measure |
|---|---|
| A stale or foreign `XSharp.CodeAnalysis.dll` is loaded in VS | Log path and version at first use (§3.6); build both assemblies together |
| The code model hits the `XSharp.VSParser` / `XSharp.CodeAnalysis` type clash at compile time | First plan task checks it; fallback extern alias |
| `System.Text.Json` becomes a VS run-time dependency | First plan task checks it; move JSON reading out of the run-time path |
| Criterion 2 (c) fails because `Build` is O(file) per update | Bench measurement before the VS run (§6.2); OI-125 |
| A consumer relies on an `XsParser` quirk (e.g. entity end lines for outlining, Q4) | Manual checklist; findings become OIs |
| Static caches are not thread-safe under the walker's parallelism | Review plus the parallel-equals-sequential test (§5.2) |
| The one-time rewalk after a parser change takes minutes on large solutions | Accepted for an opt-in; documented in the option's description |
| Broken documents: `GetParseDiagnostics` per tree (OI-114 remark) costs 1–3 ms at about a thousand diagnostics | Part of the adapter time; if it matters, the editor path skips `Unsupported` |

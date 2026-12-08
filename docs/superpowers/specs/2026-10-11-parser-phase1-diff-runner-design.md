# Phase 1, Sub-project 1: Differential Runner and IDE Adapter

| | |
|---|---|
| **Status** | Design approved in conversation, spec awaiting review |
| **Date** | 2026-10-11 |
| **Parent spec** | `2026-10-09-roslyn-style-parser-design.md` §6 Phase 1, §7.1 |
| **Basis** | branch `spike/parser-phase0` (Gate 0 passed, `2026-10-11-roslyn-style-parser-phase0-followup-report.md`) |
| **Branch** | `feature/parser-phase1-diff`, from current `origin/dev` |
| **Scope** | Core and VO dialects, the Core/VO corpus of Phase 0 (2,357 files) |

## 1. Goal

Build the oracle for Gate 1 criterion 1: a command-line runner that compares the IDE view of
a source file between `XsParser` and the new parser, field by field, over the corpus, and
writes a diff report with an allowlist.

As a side effect it delivers the IDE adapter: the code that turns an `XsSyntaxTree` into the
entities, blocks and locals the VS integration consumes.

**Success** is a reproducible, classified diff report, not zero differences. The new parser
still has known grammar gaps (Phase 0 skipped 38,788 entities on this corpus); the report
must separate those gaps from real mismatches and rank them, so it can drive grammar work.

### Out of scope

- Closing grammar gaps (namespace, using, define, structure/interface/enum/delegate/event,
  operator, `_DLL`, `VOSTRUCT`, global, try/switch/sequence, …). That is sub-project 2,
  driven by this report.
- Other dialects (FoxPro, XPP, Harbour).
- VS wiring: the VS option, classifier, outlining, keyword matching.
- Performance work.

## 2. Step 0: branch and visibility

Before anything else, and as its own reviewable change:

1. Create `feature/parser-phase1-diff` from current `origin/dev`.
2. Bring over the spike's source code: `XSharpCodeAnalysis/XSharpSyntax/**`, the
   `XsSyntaxGenerator` tool, `XSharpSyntax.Tests`, `XSharpSyntax.Bench` (with
   `XsParserBaseline`), and the two project-file changes (`XSharpVSParser.csproj` excludes
   `XSharpSyntax\**`; `Directory.Packages.props` adds `Microsoft.NET.Test.Sdk`). Of the docs,
   only the parent spec and the two Phase 0 reports move along. The evidence folder
   (`phase0-evidence/`) and the Phase 0 plan stay on the spike branch.
3. Make every `XSharp.Syntax` type `internal`:
   - the hand-written public types `XsSyntaxTree`, `XsSyntaxNode`, `XsSyntaxExtensions`,
     `XsSyntaxKind`, `XsParseMode`;
   - the 45 generated node classes, by changing the generator (`SourceWriter.cs`) to emit
     `internal`, then regenerating `XsSyntax.Generated.cs`.
4. `InternalsVisibleTo` in `XSharpCodeAnalysis/Assembly.cs`, with the existing public key, for
   exactly `XSharp.Syntax.Tests`, `XSharp.Syntax.Bench` and `XSharp.Syntax.Ide`.

There is no build switch: the code is compiled into `XSharp.CodeAnalysis.dll` but cannot be
reached by users.

**Check for step 0:**
- `XSharp.Syntax.Tests` pass;
- the compiler builds in Release;
- `RunCompilertests.cmd` gives the same result as on `dev` (same failing tests, same exit
  codes, `LogBroken.Log` identical), as in the Phase 0 Step 3 check.

## 3. Components

| Unit | Language, TFM | Purpose | Depends on |
|---|---|---|---|
| `XSharp.Syntax.Ide` | C#, netstandard2.0 | Public neutral outline model and the `XsIdeAdapter` that builds it from an `XsSyntaxTree` | `XSharp.CodeAnalysis` (through IVT) |
| `XsParserBaseline dump` | X#, net472 (existing exe, new command) | Runs `XsParser`, writes the model as JSON | `XSharp.VSParser`, `XSharp.CodeModel` from `$(VsExternalDir)` |
| `XSharp.Syntax.Diff` | C#, net9 console | Walks the corpus, runs both sides, compares, classifies, writes the report | `XSharp.Syntax.Ide`, shared corpus code |
| Allowlist | JSON file in the repo | Accepted differences, each with a reason | — |

### 3.1 `XSharp.Syntax.Ide`: the model

The public API contains no Roslyn or ANTLR types. This keeps the comparison schema and the
future VS-facing API the same thing, and lets the code model reference this assembly next to
`XSharp.VSParser` later without the type-name clash between `XSharp.VSParser` and
`XSharp.CodeAnalysis`.

The model holds the fields that today's consumers read (the database write in
`XDatabase.UpdateFileContents`, `XSharpClassifier`, outlining, `KeywordMatching`,
navigation):

- `IdeFile`: `Entities`, `Blocks`, `LocalsByEntity` (keyed by the entity's match key, §4.2).
- `IdeSpan`: `StartLine`, `StartColumn`, `EndLine`, `EndColumn` (0-based, as `TextRange`),
  `Start`, `Stop` (character offsets, as `TextInterval`).
- `IdeEntity`: `Kind` (the code model's `Kind` names), `Name`, `ParentPath`, `Namespace`,
  `Modifiers` (the code model's `Modifiers` flag names), `TypeName` (return type or value
  type), `BaseTypeName`, `Interfaces`, `TypeParameters`, `Constraints`, `CallingConvention`,
  `IsExtension`, `IsPartial`, `ClassType`, `SubType`, `Value`, `Parameters`,
  `CustomAttributes` (text), `SingleLine`, `XmlComments`, `StartOfXmlComments`,
  `SourceCode` (header text), `BlockTokens` (keyword token offsets and types), `Span`.
- `IdeParameter`: `Name`, `TypeName`, `ParamKind` (`As`, `Ref`, `Out`, `Params`, `In` as
  names, not lexer token ids), `DefaultValue`, `Span`.
- `IdeBlock`: `Keyword`, `Token` (type name, offset, line), `Children` (keyword, token),
  `Closed`, `CanJump`.
- `IdeLocal`: `Name`, `TypeName`, `LocalKind` (`As`, `Is`, implied `VAR`, undeclared),
  `IsArray`, `Expression`, `Span`.

`XsIdeAdapter.Build(XsSyntaxTree tree, IdeOptions options)` returns an `IdeFile`.
`IdeOptions` carries the dialect and the flags matching `XsParser`'s modes (blocks, locals).

### 3.2 `XsParserBaseline dump`

A new command in `Baseline.prg`, using the existing `StubProject`/`XFile`/`SourceWalker`
setup:

```
XsParserBaseline dump <listfile> <outdir>
```

For each file in the list (path and dialect per line) it lexes once with `SourceWalker.Lex`
and runs:

- `XsParser.Parse(tokens, FALSE, FALSE)` → entities (the `Parse` mode used by the model
  walker and the database);
- `XsParser.Parse(tokens, TRUE, FALSE)` → blocks (the `ParseBlocks` mode of the classifier);
- `SourceWalker.ParseLocals(source, member)` for every member with a body → locals per
  member, as `CompletionHelpers.GetLocals` does.

It maps the results to the same JSON schema and writes one file per source file. Exceptions
are caught per file and written as a crash record. The baseline process is started once per
run, in batch, not once per file.

The JSON schema is shared as a document plus a fixture file, not as an assembly (§6.4).

### 3.3 `XSharp.Syntax.Diff`

```
XSharp.Syntax.Diff [--corpus core-vo] [--files <glob>] [--allowlist <file>]
                   [--baseline <file>] [--update-baseline] --out <dir>
```

1. It builds the corpus list with the Phase 0 corpus code (`Corpus.cs`, moved into a file
   shared by tests, bench and the runner). The dialect comes from `Corpus.DialectFor`.
2. It runs `XsParserBaseline dump` for the list → `<out>\old\*.json`.
3. In-process, for each file, it parses with the new parser in IDE mode using the same lexer
   options, runs the adapter, and writes `<out>\new\*.json`.
4. It compares and classifies (§4), then writes `<out>\report.md` and `<out>\report.json`.

## 4. Comparison rules

### 4.1 Normalization in the adapter

The adapter follows `XsParser`'s conventions wherever consumers depend on them, so that a
difference means something:

- **Entity end:** the last non-trivia token before the next entity, or the `END` token that
  closes it. This is the rule of `XsParser`'s `WithEnd`.
- **Spans:** both the line/column range and the character interval are produced and compared.
- **Types:** compared as written text. `XsParser`'s defaults are applied, because consumers
  see them:
  - `OBJECT` for a missing type in Core, `USUAL` in other dialects;
  - `USUAL` for untyped parameters when untyped parameters are allowed;
  - every parameter `USUAL`/`As` under the Clipper calling convention.
- **Parameter and local kinds:** compared by name.
- **Pseudo-entities:**
  - preprocessor directives (`#include`, `#define`, `#command`, …) are built from directive
    trivia, as in `XsParser.ParsePPLine`;
  - an attribute line without a following entity becomes an attribute entity.
- **Excluded fields:** fields `XsParser` never sets are not compared and are listed in the
  report header: `Dialect`, `GenericArgs`, `DeclaringType`, and `InitExit` (computed in
  `ParseFuncProc` but never assigned).

### 4.2 Matching

- **Entities** match by the key (parent path, kind, name, occurrence index among equal keys).
- **Blocks** match by the character offset of their opening token.
- **Locals** match within their matched entity, by (name, occurrence index).
- Anything without a partner is reported as `missing-in-new` or `extra-in-new`.

### 4.3 Classification

For every difference the first rule that applies wins:

1. **crash.** Either side threw for this file. Reported separately; never allowlisted.
2. **unsupported.** The new tree has a skipped entity, an opaque statement or an error mark
   that overlaps the span involved. These are counted per construct (the construct names of
   Phase 0's `unsupported-constructs.json`).
3. **allowlisted.** The difference matches an allowlist entry.
4. **mismatch.** A real difference: file, line, entity key, field, old value, new value.

### 4.4 Allowlist

A JSON array. Each entry has:
- `files` (glob),
- optional `entityKind`, `field` and `rule` (`missing-in-new`, `extra-in-new`, `value`),
- optional `old` and `new` value patterns,
- a mandatory `reason`.

An entry without a reason is a load error. The report lists entries that matched nothing, so
stale entries get removed.

## 5. Report and exit code

`report.md` contains:

- run header: commit, corpus, file count, excluded fields;
- totals per category, and per field for mismatches;
- the ranked list of unsupported constructs (files, differences);
- the first 20 mismatches per field, with a three-line source excerpt from each side;
- the allowlist entries that matched nothing.

`report.json` holds the same data in full, so runs can be compared over time.

**Exit code:** non-zero if there is any crash, or if the mismatch count is above the stored
baseline (a ratchet file in the repo). `--update-baseline` writes the current count. The
runner can go into CI later without being red on day 1.

## 6. Testing

1. **Adapter unit tests** in `XSharp.Syntax.Tests`, one small source per construct the spike
   supports:
   - function, class, method, constructor, property, field;
   - parameters (each kind, defaults, Clipper calling convention);
   - locals (`LOCAL … AS`, `IS`, `VAR`, arrays);
   - blocks: if/elseif/else, do while, for, foreach, do case;
   - preprocessor lines and standalone attribute lines.

   Each test checks the expected model values directly, without `XsParser`.
2. **Comparer unit tests:** hand-built model pairs for matching, each classification rule,
   allowlist matching (including an entry without a reason and an entry that matches
   nothing), and the ratchet.
3. **Self-check:** comparing the old side with itself over the corpus must give zero
   differences. This catches non-determinism in the dumper and in matching.
4. **Schema guard:** one JSON fixture is read by the C# reader and produced by the X# dumper
   from a fixed source, so the two serializers cannot drift.
5. **Step 0 check** (§2).

## 7. Done criteria

1. Step 0 is ready to merge: the types are internal, and the compiler tests are unchanged
   against `dev`.
2. The runner completes on all 2,357 Core/VO files with zero crashes on either side.
3. A first report is committed. It has totals per category, the ranked list of unsupported
   constructs, and the mismatches. Every mismatch class with 10 or more occurrences has been
   reviewed and is one of:
   - fixed in the adapter;
   - allowlisted with a reason;
   - listed as a known new-parser bug for sub-project 2.
4. The ratchet baseline is committed. The runner is documented with one command line.

## 8. Risks

| # | Risk | Mitigation |
|---|---|---|
| D1 | Normalization hides real differences: the adapter copies an `XsParser` quirk that consumers do not actually need | Every normalization rule is listed in §4.1 and in the report header; adding one needs a reason, like an allowlist entry |
| D2 | Entity matching by name fails on overloads or on partial classes merged by `XsParser` | Occurrence index in the key; partial merging is done on both sides before matching |
| D3 | The per-member `ParseLocals` path wraps members in a synthetic class header, so its spans differ from a whole-file parse | Locals are compared after `XsParser`'s own line/position shift; leftover shifts are an allowlist class with a reason |
| D4 | The unsupported-construct rule hides too much while the grammar has gaps | The report shows unsupported counts per construct and per field; they shrink as sub-project 2 closes gaps |
| D5 | The baseline uses `XSharp.VSParser`/`XSharp.CodeModel` from `Artifacts\Shared`, which can be stale | The report header prints the path and timestamp of both DLLs as loaded |

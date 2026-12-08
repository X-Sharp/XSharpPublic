# XsSyntaxGenerator: fork notes

Fork of `src/Roslyn/src/Tools/Source/CompilerGeneratorTools/Source/CSharpSyntaxGenerator/` (the Roslyn
`Syntax.xml` → C# generator), console mode only. It generates the green and red node classes and the green
`XsSyntaxFactory` of the Roslyn-style X# parser from
`src/Compiler/src/Compiler/XSharpCodeAnalysis/XSharpSyntax/Syntax.xml` into
`XSharpSyntax/Generated/XsSyntax.Generated.cs`. That file is tracked, so regenerating it shows up as a normal
change. The `Generated/` folder is matched by a `.gitignore` rule, so only a **new** file in it needs `git add -f`.

## Regenerate

From the repository root, with `<repo>` the absolute path of the repository (the `src\` folder needs its trailing
backslash; inside the double quotes it is written as `\\` so that the closing quote is not escaped):

```
dotnet run --project src/Compiler/src/Tools/XsSyntaxGenerator "-p:SolutionDir=<repo>\src\\" -p:Platform=AnyCPU -- src/Compiler/src/Compiler/XSharpCodeAnalysis/XSharpSyntax/Syntax.xml src/Compiler/src/Compiler/XSharpCodeAnalysis/XSharpSyntax/Generated
```

`SolutionDir` is needed because the Arcade `Directory.Build.props` derives the output folder from it (without it
the output goes to `C:\Artifacts`). The output is deterministic (CRLF, UTF-8 with BOM, independent of the platform).
Alternative: `msbuild src/Compiler/src/Tools/XsSyntaxGenerator/XsSyntaxGenerator.csproj -restore -p:Configuration=Debug -p:Platform=AnyCPU "-p:SolutionDir=<repo>\src\\"`,
then run `Artifacts/bin/XsSyntaxGenerator/Debug/net9.0/XsSyntaxGenerator.exe <Syntax.xml> <output folder>`.

Node kinds are not generated: every `<Kind>` in Syntax.xml must exist in `XsSyntaxKind.cs` (the build fails otherwise).

## Changes against the Roslyn original (answers O1)

Counted with `git diff --no-index --numstat --ignore-cr-at-eol <original> <fork>` per file.

| File | Added | Removed | What |
|---|---:|---:|---|
| `SourceWriter.cs` | 57 | 157 | see below |
| `AbstractFileWriter.cs` | 10 | 2 | green/red type-name mapping (`GreenTypeName`), namespace |
| `Program.cs` | 11 | 99 | one mode, one output file, CRLF output; grammar/test/signature modes removed |
| `TreeFlattening.cs`, `Model/*.cs` (9 files) | 9 | 9 | namespace `CSharpSyntaxGenerator` → `XsSyntaxGenerator` only |
| **Total** | **87** | **267** | of 3,833 original lines (2,673 lines in the kept files) |

Not carried over: `SourceGenerator.cs` (source-generator mode), `TestWriter.cs`, `SignatureWriter.cs`,
`Grammar/GrammarGenerator.cs` (needs the C# `SyntaxKind`), `IsExternalInit.cs`, the csproj (replaced by a 10-line
`XsSyntaxGenerator.csproj`).

`SourceWriter.cs` in detail:
- **Renames (24 lines, mechanical):** `SyntaxKind` → `XsSyntaxKind`; `SyntaxFactory` → `XsSyntaxFactory` (green);
  `InternalSyntax.CSharpSyntaxNode` → `InternalSyntax.XsGreenNode` (red constructors); `CSharp.Syntax.X` →
  `global::XSharp.Syntax.X` (green `CreateRed`); green base / list element types through `GreenTypeName`
  (red `XsSyntaxNode`/`SyntaxToken` vs. green `XsGreenNode`/`XsGreenToken`, which do not share names as in C#).
- **Removed output (semantic):** the `SyntaxFactoryContext` constructor (13 lines), green and red `Accept` calls,
  red `Update` / `With*` / `Add*` calls (they need the red factory), and the three-file `WriteMain` /
  `WriteInternal` / `WriteSyntax` entry points (replaced by one `WriteAll`, ~45 → ~24 lines). The writer methods for
  visitors, rewriters, the context-aware green factory and the red factory are still in the file, unused, so upstream
  diffs stay small.
- **Red abstract nodes without `With*` / `Add*` (2 lines added, 71 removed):** an abstract node with fields
  (`BaseParameterListSyntax.Parameters`) got abstract `With*Core` / `Add*Core` members (and `new` `With*` / `Add*`
  forwarders for the fields of an abstract base), which the concrete red nodes, whose `With*` / `Add*` output is off,
  would have to implement. The abstract node now gets only its abstract field properties.
- **Green `Update` parameter types:** go through the type mapping (3 lines).
- **Green `GetSlotCount` (6 lines):** `GreenNode` stores the slot count in 4 bits and calls `GetSlotCount()`
  from 15 slots on; Roslyn has no such node, the X# `TypeDeclarationSyntax` has 16 slots, so the writer emits the
  override for nodes with 15 or more fields.
- **Nodes without fields (4 lines added, 1 removed):** Roslyn has no node without fields; the X#
  `OmittedExpressionSyntax` (an element left out of a codeblock's comma body) has none. The green `Update` writes no empty
  `if (` for it, and the green factory skips the `SyntaxNodeCache` lookup (it has no overload without children).

So the *semantic* change is about 30 lines: a type-name mapping plus switching off output the parser does not need.
Everything else is renames.

## Core abstract members implemented as `throw new NotSupportedException()`

`XsSyntaxNode` (red, `SyntaxNode`):
- `ReplaceCore<TNode>`
- `ReplaceNodeInListCore`, `InsertNodesInListCore`
- `ReplaceTokenInListCore`, `InsertTokensInListCore`
- `ReplaceTriviaInListCore`, `InsertTriviaInListCore`
- `RemoveNodesCore`
- `NormalizeWhitespaceCore`
- `IsEquivalentToCore`

`XsSyntaxTree` (`SyntaxTree`):
- `GetDiagnostics(SyntaxNode)`, `GetDiagnostics(SyntaxToken)`, `GetDiagnostics(SyntaxTrivia)`,
  `GetDiagnostics(SyntaxNodeOrToken)` (four of the five overloads; the tree-level
  `GetDiagnostics(CancellationToken)` is implemented and returns the parse diagnostics)
- `GetLineMappings`, `HasHiddenRegions`
- `GetChangedSpans`, `GetChanges`
- `IsEquivalentTo`
- `GetReference`
- `WithRootAndOptions`, `WithFilePath`

`XsGreenNode` (green, `GreenNode`): `GetStructure` (no structured trivia).
The `XsGreenToken` / `XsGreenTrivia` also throw for `SetAnnotations`, `SetDiagnostics`, `GetStructure`,
`CreateSeparator` and `CreateRed`.

Implemented for real: `XsSyntaxNode.Language`, `Kind()`, `SyntaxTreeCore` (a detached root gets a tree on demand);
`XsSyntaxTree.ParseText` (full parse, IDE or compiler mode), `WithChangedText` (incremental reparse, typed form
`ParseIncremental`), `GetDiagnostics(CancellationToken)` / `GetParseDiagnostics`, `Root`, `Text`, `Options`,
`FilePath`, `Length`, `Encoding`, `TryGetText`/`GetText`, `TryGetRootCore`/`GetRootCore`/`GetRootAsyncCore`,
`GetLineSpan`, `GetMappedLineSpan`, `GetLocation`.

## Is the fork maintainable?

Yes. The generator is small and stable upstream; the X# fork is 72 added / 193 removed lines of 2,673 kept lines,
and the semantic part is one type-name mapping plus disabled output. The Core `SyntaxNode` / `SyntaxTree` /
`GreenNode` contract worked for a non-C# language inside XSharp.CodeAnalysis without changing Core: the generated
code compiled for netstandard2.0 and net9.0 without warnings on the first try. Known limits of the fork:
- Abstract nodes with fields would still emit red `With*Core` / `Add*Core` abstract members that nothing implements
  (Syntax.xml has none today); turn those off too before adding fields to abstract nodes.
- Red factories, red `Update`/`With*`, visitors and rewriters are not generated. Re-enabling them needs X# versions of
  `CSharpSyntaxVisitor` / `CSharpSyntaxRewriter` (hand-written bases) and a red `SyntaxFactory.Token`.
- `GreenTypeName` (`AbstractFileWriter.cs`) maps red to green type names with a naive string `Replace` of
  `SyntaxToken` and `XsSyntaxNode`. A field type such as `SyntaxTokenList` or `SyntaxNodeOrTokenList` in Syntax.xml
  would therefore generate a wrong green type (`SyntaxTokenList` becomes `XsGreenTokenList`, which does not exist;
  `SyntaxNodeOrTokenList` is not mapped at all and stays a red type in green code). Syntax.xml uses neither today; replace the
  `Replace` with an exact-name mapping before adding such fields.

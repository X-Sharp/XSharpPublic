# Compiler Bridge Prototype (Study Step 1): Design

| | |
|---|---|
| **Status** | Criteria confirmed by the user 2026-11-22 (criteria 1–3, location Bench; token map and cost a checkpoint) |
| **Date** | 2026-11-22 |
| **Parent** | `2026-11-22-compiler-front-end-study.md`, option A' (section 3), gate 2 (section 5.2), phase 1 (section 6.1) |
| **Branch** | `hpetriffer/compiler-bridge-prototype` (local; based on the parser branch) |
| **Timebox** | about one week (5 working days, hard stop on day 6 with whatever numbers exist) |
| **Deliverable** | `docs/superpowers/specs/<date>-compiler-bridge-prototype-report.md` |

## 1. Intent

The study recommends a tree bridge (`XsSyntaxNode` → ANTLR contexts) and names one unknown that decides go or no-go:
how far the new parser's **Compiler-mode tree** deviates in **shape** from ANTLR's parse tree. The oracle C1 compares
verdicts only. This prototype measures the shape, by building a partial bridge and comparing its output with ANTLR's
tree file by file, and turns the study's phase 2 and 3 estimates (20–35 and 15–40 PD) into numbers backed by data.

It is a measurement, not a product step: the compiler is not touched, nothing ships, and "the differences are too many"
is an allowed and useful outcome.

## 2. Goals, non-goals, anti-goals

**Goals**

- G-1 A bridge that builds, for the bridged scope, the same `XSharpParser.*Context` objects ANTLR would build: the
  labeled-alternative subclass, the labeled fields (`context.Expr`, `context._Args`, …), parents, `Start`/`Stop`,
  rule-argument fields, and `XTerminalNodeImpl` children over the **original** `XSharpToken`s of the preprocessed stream.
- G-2 A tree-equality runner over the repo corpus, the fixture corpora and the external bases A and B: per file and per
  member unit, *identical*, *different* (with a difference class), or *not bridged* (with the node kinds that stopped it).
- G-3 Difference classes by frequency with examples, mapped to OI-040..053 where known and new OI entries otherwise, each
  judged "fixable in the new parser without harming the IDE gates", "needs a bridge-side rule", or "hard".
- G-4 Cost per file: bridge time against the new parser's parse time and ANTLR's parse time.
- G-5 Effort estimate for closing the gaps (study 6.1 phases 2 and 3) and a go/no-go recommendation.

**Non-goals**

- No change to the compiler (`XSharpCodeAnalysis` parser, transformation, binder) or to the new parser. Shape
  differences are measured and classified, not fixed. (A one-line fix that would unblock measurement is noted, not made.)
- Not running `XSharpParseErrorAnalysis` or the transformation on the bridged tree (that is phase 2/4 work); the
  comparison is purely structural. One optional smoke check is in section 5.6.
- Not bridging XPP, FoxPro, Harbour class forms, VO `DECLARE`, UDC-specific shapes beyond what the Core/VO corpora need;
  files of those dialects are run but mostly land in "not bridged".
- No syntax-error files: a file where either parser reports an error is skipped (counted) — the bridge is for valid code.

**Anti-goals** (a "working" prototype that would still be a failure)

- A share that looks good because the comparison is lax (e.g. `ToStringTree()` only, which hides wrong alternative
  classes and wrong labeled fields), or because hard constructs were quietly declared "not bridged".
- A bridge that consults ANTLR (re-parses fragments, copies ANTLR's tree) to get the right answer: every context must be
  derived from the new tree and the token stream alone.
- Any repo file that names, quotes or locates the external bases.

## 3. Constraints

- Tooling only; the new code needs internals of `XSharp.CodeAnalysis` (`XsSyntaxTree.ParseTokens`, green/red nodes), so
  it must live in an assembly that already has `InternalsVisibleTo`: `XSharp.Syntax.Ide`, `XSharp.Syntax.Bench`,
  `XSharp.Syntax.Tests`. A new assembly would need a new IVT line in `XSharpCodeAnalysis/Assembly.cs` = a product change.
- Builds with `-p:Platform=AnyCPU` and `-p:SolutionDir=<worktree>\src\`; no "CSharp" in new identifiers; git checkout
  rewritten `XSharpCodeAnalysis/Generated/*.cs` header lines; no xslint.
- Measurement runs pinned to the P-cores (mask `0xFFFF`, the Bench `AffinityGuard` / EcoQoS opt-out).
- External bases read only, results summarized in the report without names, paths or code; examples from them are
  described in words or reduced to an invented minimal snippet.

## 4. Approaches

| | Where | Pros | Cons |
|---|---|---|---|
| **P1 (recommended)** | Bridge + runner in `XSharpSyntax.Bench` (new command `--bridge-trees`), folder `Bridge/` | IVT already there; a tool, never shipped; corpus, dialect lookup, pinning, QoS and timing helpers exist; no effect on any gate | Not yet next to the oracle in the Diff runner; phase 2 moves it (cheap: the bridge is a self-contained folder) |
| P2 | Bridge in `XSharpSyntax.Ide` (net9.0 only), runner as a mode of `XSharpSyntax.Diff` | Where the study puts gate 2; reuses scope/allowlist/report | `XSharp.Syntax.Ide` ships in the VS code model (netstandard2.0); Diff has no IVT and its report/baseline machinery is heavy for a one-week prototype |
| P3 | New project `XSharpSyntax.Bridge` | Clean separation | Needs an IVT line in the compiler assembly (product change) — would need the user's OK |

My call: **P1**. The report states where gate 2 should live for phase 2 (most likely P2 with the bridge in its own
source folder linked into both).

## 5. Design

### 5.1 Pipeline per file

1. Lex + preprocess once, exactly as `XsOracle.Preprocess` (refactor-free: the prototype copies those ~40 lines; the
   original stays untouched).
2. ANTLR: `XSharpParser.source()` / `foxsource()`, SLL then LL — keep the tree. Time it.
3. New parser: `XsSyntaxTree.ParseTokens(tokens, options, Compiler, pragmaOptions)`. Time it. Skip the file
   (category *syntax error*) if either side reports an error.
4. Token map: the default-channel, non-EOF tokens of the preprocessed stream in order ↔ the non-missing, non-EOF tokens
   of the new tree in order. Verified per file (same count, same type per position); a mismatch is category
   *token-map failure* (itself a finding — the bridge depends on it).
5. Bridge: build the context tree from the red tree + token map. Time it.
6. Compare (5.3), classify (5.4).

### 5.2 The bridge

- One builder per node kind (`XsSyntaxKind` → method), producing the context subclass of the alternative ANTLR would
  pick. Many-to-one and one-to-many mappings are both expected (e.g. one `BinaryExpressionSyntax` → `BinaryExpressionContext`
  with `Left`/`Op`/`Right`; a `NameExpressionSyntax` → `PrimaryExpressionContext` → `NameExpressionContext` → `SimpleNameContext`
  chain; `ParenthesizedExpressionSyntax` → `PrimaryExpressionContext` → `ParenExpressionContext`).
- Contexts are created with the generated public constructors `(ParserRuleContext parent, int invokingState)` and, for
  labeled alternatives, the base context + `CopyFrom`, as the generated parser does. `invokingState` is not compared (it
  is an ATN state number; the transformation does not read it) — noted as a known non-goal of the comparison.
- Terminals: `XTerminalNodeImpl` over the original `XSharpToken` (by ordinal), added with `AddChild`, parent set.
- `Start`/`Stop`: the first and last original token of the context (ANTLR's rule: `Stop` is the last consumed token;
  for an empty rule `Stop` precedes `Start`).
- Labeled fields set exactly as the generated rule methods do, including the list labels (`_Exprs`) and the implicit
  last-element fields (`_expression`). Rule-argument fields (e.g. `memvar[$Token]`) are set from the new tree.
- `eos`: ANTLR's `eos` rule consumes one or more `EOS` tokens; the bridge reproduces it from the `Eos` token and its
  neighbours in the token map.
- **Unbridged**: a node kind without a builder (or a shape the builder does not handle) throws a typed
  `NotBridgedException(kind, reason)`; the runner catches it at the member unit (5.3) and records it.

### 5.3 Comparison and units

- **Unit** = one entity under `source` (function, procedure, class with its members, define, global, …) and, inside a
  type, one class member. Units are matched between the two trees by their token range `[first ordinal, last ordinal]`.
  A unit of one tree with no range-equal unit in the other is a *different* unit (class "unit boundary").
- **Equality** of two units = structural equality of the subtrees, node by node:
  - same context class (the labeled-alternative subclass, not just the rule name);
  - same number and order of children; terminals the *same token object*;
  - same `Start` and `Stop` token objects;
  - same labeled fields: every public field of the context class whose type is a context, `IToken` or a list of those,
    pointing to the corresponding node/token (compared by position in the compared tree), and same rule-argument fields.
- Also recorded, as the user asked and for comparison with the study: equality of `ToStringTree()` of the whole file.
  The report shows how many files are `ToStringTree`-equal but structurally different (the gap between the two checks).
- The first divergence of a different unit is recorded as a path (rule chain), the ANTLR and bridged node at that point
  and the source line; this feeds the classification.

### 5.4 Categories and metrics

Per file: *identical*, *different*, *partly bridged* (some units not bridged, all bridged units identical),
*not bridged*, *syntax error* (skipped), *token-map failure*, *crash*. Per unit: *identical*, *different*, *not bridged*.

Main metric: **identical units / bridged units**, per corpus; secondary: identical files / fully bridged files; and
bridged units / all units (coverage). Not-bridged counts per node kind and per file.

Difference classes: a small rule table in the runner assigns a class from the divergence point (e.g. "cast vs paren",
"alias + prefix op", "generic call vs comparison", "query clause cast", "WITH", "eos grouping"), defaulting to
`unclassified:<antlr-rule>/<bridged-rule>`; the report lists classes by frequency with an example each (repo examples
quoted, external ones described or reduced).

### 5.5 Corpora

As the diff tool uses them: the repo corpus (`CorpusFiles` / `BenchCorpus`: `src/CompilerTests/Applications/**`,
`src/Runtime/**`, dialect per project), the fixture folders the diff tool runs (`IdeFixtures`, `FoxFixtures`), and the
external bases A and B with the dialect/options the oracle runs used (VO, NoStdDefs). Foreign-dialect files are run and
reported separately; they are not part of the main metric.

### 5.6 Cost and an optional smoke check

Timing per file: ANTLR (SLL+LL as compiled), new parse, token map + bridge; warm, median of 3 passes on the repo corpora,
1 pass after warm-up on base B (as in study 4.1), pinned to the P-cores.

Optional, only if time remains: run `XSharpParseErrorAnalysis` + the Core transformation over a few fully identical
bridged files and compare the generated C# (`ToFullString`) with the ANTLR path, to confirm "equal trees ⇒ equal output"
in practice (no compiler change: both are callable through internals from Bench).

## 6. Go/no-go criteria (proposal — to be confirmed by the user)

**Go** for phases 2/3 when all hold:

1. **≥ 95% identical units within the bridged scope**, on each of the four corpus groups (repo Core/VO, fixtures, base A,
   base B) separately.
2. **Bridged scope is representative**: ≥ 80% of the units of the Core/VO corpora are bridged (otherwise the 95% says
   little; then the result is "inconclusive, extend the bridge", not go).
3. **Every difference class is explained** (cause in the new parser, in the bridge, or a deliberate IDE reading) and
   judged fixable without harming the IDE gates (oracle C1, the diff gates repo/A/B, colorization seam), with a rough
   effort per class.
Checkpoint, not a criterion (user, 2026-11-22): **token map and bridge cost.** If the ordinal token map fails on valid
files, or the bridge costs more than the new parser's parse time per corpus (the study's speed premise), the work stops
there with a question to the user, who decides how to go on.

**No-go** when a class affects many files and needs a reading the IDE does not want (study risk S1) with no cheap
bridge-side resolution, or the token map fails structurally.

## 7. What is left to the builder

The builder table (which context class each node kind maps to), the classification rules, the exact report layout, and
which node kinds are covered first (order: statements, expressions, then entities, driven by the not-bridged counts).

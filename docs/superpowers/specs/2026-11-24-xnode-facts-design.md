# XNode Facts: Downstream Compiler Code without ANTLR Context Types (Study Step 4a)

| | |
|---|---|
| **Status** | Design, waiting for approval |
| **Date** | 2026-11-24 |
| **Parent** | `2026-11-22-compiler-front-end-study.md` section 13.3 step 4a; open item OI-289 |
| **Catalogue** | `2026-11-24-xnode-facts-catalogue.md` (every downstream site, IDs D1, E7, T6, ... used below) |
| **Branch** | local, on top of the bridge work (see Constraints); not for upstream before the X# developers' go |

## 1. Intent

The compiler's code after the parse-tree transformation (binder, lowering, symbols, emit, the `#if XSHARP` parts of Roslyn)
asks questions about the source through `XNode`, the ANTLR context the transformation attached to each C# syntax node. It
casts `XNode` to `XSharpParserRuleContext` or to a concrete `XSharpParser.*Context`, reads labeled fields (`Op`, `Expr`,
`As`, `Data`, ...) and walks `Parent` and `GetChild(0)`. The catalogue counts **103 such sites in 31 files** (plus the five
fact properties that already exist in `XSharpSyntaxTree.cs` and are used by 18 callers).

This work puts every such question behind a named **fact** on the syntax node. Today the ANTLR contexts answer the facts,
with exactly the code the sites use now, moved. Later (study step 3) the lowering's side object for an X# node answers
them, family by family, and downstream code does not change again.

**Why now, before any lowering family moves:** the calibration spike (study section 13.1) showed that each converted
family breaks the downstream sites it reaches, one at a time, as crashes. Doing all of them once, behaviour-neutral and
byte-checkable, takes that work out of every later family, and it isolates the tree-shape differences between ANTLR and the
X# tree (study F3) in one place: the fact implementations.

## 2. Goals, non-goals, anti-goals

**Goals**

- G1. No code in the downstream scope (section 4) references `XSharpParserRuleContext`, an `XSharpParser.*Context` type, a
  context interface (`IMemberContext`, `ICallContext`, `IMultiElementContext`, ...), or walks `Parent`/`GetChild` over
  contexts. It uses only fact accessors on syntax nodes and the members `IXParseTree` declares itself (`Position`,
  `FullWidth`, `SourceFileName`, `Line`, `Column`, `SourceSymbol`, `GetLocation`, `CsNode`); the members it inherits from
  ANTLR's `IParseTree` (`Parent`, `GetChild`, `ChildCount`, `GetText`, `Payload`, ...) are not used downstream. Where a site
  needs the source text (D1, E3) that becomes a fact. (My call after review: otherwise the step-3 side object would have to
  imitate ANTLR's tree navigation, which is what this work removes.)
- G2. The compiler output is unchanged: byte-identical assemblies and PDBs, identical diagnostics, under `/parser:antlr`
  and `/parser:xs`.
- G3. The facts are phrased as questions about the source ("which member-access operator was written?"), not about ANTLR
  rules, so that a different tree can answer them. Allowed in fact signatures: `XSharpToken` and the `XSharpLexer` token-type
  constants (the token written is a source-level answer, and the token core stays after ANTLR, study section 9),
  `IXParseTree` for position answers, and `MemberData` / `MemVarFieldInfo` as live references (5.4). Not allowed: context
  types, rule kinds, child indexes. (My call after review.)
- G4. A mechanical check (a script) proves G1 and keeps it true.

**Non-goals**

- Implementing the facts for the X# tree or the spike's `XsNodeRef` (that is step 3, family by family).
- The cross-tree pass `XSharpCompilerGeneratedCode.cs` (catalogue section 3): it calls back into the transformation with
  contexts and belongs to the front end; it moves with the entity lowering in step 3.
- The VS-facing API of `VsParser.cs`, the transformation files, `XSharpParseErrorAnalysis`, the preprocessor, the token
  streams on the compilation unit (`XTokens`, used by T8; it is a lexer stream, not a tree).
- Moving `MemberData` from the tree to the symbols (see section 5.4).

**Anti-goals (a failure even if it works)**

- Any change in compiler behaviour, including exception paths (a site that throws today on a missing or terminal `XNode`,
  such as CO1, keeps throwing; accessors add no null-safety the site did not have, and keep the null checks it had), and
  fixing the quirks the catalogue found (D13/D14 "first token is NIL" instead
  of "is the NIL literal", the `Start.Line` versus `SourceSymbol.Line` difference of CO1, the unsynchronised `MemberData`
  write of E7). They are recorded as open items and fixed separately, never inside this work.
- Facts that leak the ANTLR shape through their signature (returning a context, a rule kind, a child index, an
  `XSharpParser` token type where a source-level answer is possible).
- A second copy of the logic: the context-side implementation is the moved site code, not a rewrite that might differ.

## 3. Constraints

- Line endings CRLF, UTF-8 with BOM for code files; prefer edits over rewriting scripts; never run xslint in XSharpPublic.
- `XSharp.CodeAnalysis` sources are rewritten by the bootstrap build (CSharp → XSharp): no new identifier may contain
  "CSharp".
- Roslyn files change only inside `#if XSHARP` blocks.
- Parts of `Parser/` compile into `XSharp.VSParser` (`VSPARSER` defined): fact code lives under `#if !VSPARSER` like the
  existing compiler-only members.
- Branch: a new local branch from the head of `hpetriffer/compiler-front-end-study-next` (which contains the bridge
  branch `hpetriffer/compiler-bridge-prototype` and the study). Local commits are fine; nothing is pushed or merged
  without the user. (My call: a branch of its own keeps the facts work reviewable apart from the bridge.) The user decided
  (2026-11-24) that this is preparation on the bridge line, not an upstream PR of its own. The commits still use no bridge
  type and no bridge option, so that they could later move onto `dev` alone (verified then with `/parser:antlr` only).
- Builds: `-p:Platform=AnyCPU` and `-p:SolutionDir=<worktree>\src\`; generated parser files are never committed with
  regenerated headers.

## 4. Scope

Downstream = `src/Compiler/src/Compiler/XSharpCodeAnalysis/**` except `Parser/XSharpTreeTransformation*.cs`,
`Parser/XSharpParseErrorAnalysis.cs`, `Parser/XSharpParserCode.cs`, `Parser/XSharpLanguageParser.cs`,
`Parser/XSharpErrorStrategy.cs`, `Parser/XSharpLexer*.cs`, `Parser/XSharpTokenExtensions.cs`,
`Parser/XSharpClearSequences.cs`, `Parser/XSharpCompilerGeneratedCode.cs`, `VsParser/**`, `Preprocessor/**`,
`Generated/**`, `Antlr4.Runtime/**`, `XSharpSyntax/**`; plus `src/Roslyn/src/Compilers/**` inside `#if XSHARP` (tests
excluded). `Parser/XSharpParserRuleContext.cs` is in scope only for its doc-comment code that reads the `XNode` of C#
nodes (catalogue DC1..DC3). This is the catalogue's scope; its section 1 lists all 103 sites.

## 5. Design

### 5.1 Layers

```
downstream site ──► fact accessor on the syntax node (red and green)       XSharpSyntaxTree.cs, partial SyntaxNode / CSharpSyntaxNode
                        │  null handling, the "nearest tagged ancestor" rule
                        ▼
                    IXNodeFacts (interface, implemented by the XNode object)  Parser/, compiler-only
                        │
                        ▼
                    context implementation: the moved site code               Parser/, partial classes of the contexts or one
                                                                              static ContextFacts class switching on the type
```

- **Fact accessors** extend the pattern of the five existing properties (`XIsNil`, `XIsCodeBlock`, `XIsMissingArgument`,
  `XIsExplicitTypeCastInCode`, `XCodeBlockSource`): `X`-prefixed members on `SyntaxNode` (red) and, where downstream holds
  green nodes, on the green `CSharpSyntaxNode`. They are the only thing downstream calls.
- **`IXNodeFacts`** is a new interface for the object behind `XNode`. The accessor obtains `XNode` exactly as today and asks
  `XNode as IXNodeFacts`. For the non-position families an object that does not implement a fact gives the answer the site
  gives today when its context cast fails (false / null / None). The position family is different: sites read `Position`,
  `FullWidth` and tokens from any `IXParseTree`, terminals included (T3, T7, CL1), so terminals (`XTerminalNodeImpl`)
  answer the position facts too, with the code the sites use for them today.
- **Context implementation:** `XSharpParserRuleContext` implements `IXNodeFacts`. The code of each site moves there
  unchanged in meaning (type tests, field reads, parent walks). Where it is the same question asked at several sites, one
  implementation serves all of them only if the sites' code is identical in effect; otherwise they stay separate facts
  (anti-goal: no behaviour change through merging).

### 5.2 The "nearest tagged ancestor" rule

A red node's `XNode` is its green node's `XNode`, or else its parent's (`XSharpSyntaxTree.cs:241`). Several sites depend on
this on purpose (catalogue section 0: E4/E5, RD1, CO1 and the existing facts). The accessors keep using that `XNode`, so the
rule is preserved without any change. Green-node accessors keep the green behaviour (no inheritance), as the sites using
green nodes do today.

### 5.3 Fact families

The catalogue proposes 52 fact names (section 5) and their merge candidates. They group into families; the interface
groups its members the same way, and a family returns a small value type where a site reads several related answers.

| Family | Answers (catalogue fact names) | Sites |
|---|---|---|
| Position | `GetSourceLocation`/`GetSourceSpan`, `SourceLine`, `SourceFileName`, `SequencePointNode`, `EndOfFileSourceNode`, `DefineOrUdcOriginSpan`, `HasXSharpSource`, `IsScript` | G-category sites, T1..T9, CL1, SL1, RE1, CO1, RP1 |
| Member access | operator written (Dot / Colon / ColonColon / DotColon) of the node, of the invoked expression, of an assignment target; name text; FoxPro field access (area, field, M-prefix, receiver is simple name or SELF); `IsMemberAccess`; `TypeOrNamespaceWrittenWithColon` | D1..D8, D11, D12, E4, E5, E8, L1..L5, CC4, RB1 |
| Cast | cast form (none / VO cast / VO conversion), `IsCastClassExpression`, the enclosing cast form (V3), the existing `XIsExplicitTypeCastInCode` | E1, E2, R2..R4, C1, C2, V2, V3 |
| Literal and operator tokens | NIL / NULL_PTR / NULL_PSZ / null-or-zero literal tests, numeric literal text, binary and assignment operator written, aliased expression | D13, D14, S2..S4, O1..O6, V1 |
| Declaration | declared with IS, typed-pointer type name, DEFINE name / explicit type / define initializer, FoxPro DIMENSION, class variable, ACCESS/ASSIGN property, explicit VIRTUAL / OVERRIDE, Clipper calling convention and parameter count | CC1..CC3, I1..I6, F1..F5, S1, RC1, RS1..RS3, M1..M3, P1..P4, Y1, RD1, MC1, O7 |
| Argument and call context | written with OUT, has REF arguments, direct argument / assignment operand (D13/D14 parents), QOUT statement argument, source call, invoked expression text | D9, D10, D13, D14, CC5, CC6, L6, R1, I4, I6 |
| Member info | today's `MemberData` of the enclosing member (memvar level, memvars, undeclared, PCount, Clipper), memvar/field lookup by name (E6), and the one write: mark the enclosing member as having undeclared variables (E7) | MC2, X1, E6, E7, Y1 |

The exact member names, the value types and the split between properties and methods are left to the plan, within the
rules of 5.1 and G3. The catalogue's per-site rows are the specification of each fact's current behaviour.

### 5.4 The write from the binder (E7)

`Binder_Expressions.cs:1356` walks to the enclosing member and sets `Data.HasUndeclared = true`; lowering reads it later
(`MethodCompiler.cs:88` → `LocalRewriter_XBase.cs:458`). The facts layer exposes this as one explicit operation on the
member-info family ("mark the enclosing member: has undeclared variables"), implemented by the moved code, so the
behaviour (including its unsynchronised read-modify-write) stays as it is. The member-info facts return the live
`MemberData` object, not a copy, so that lowering (MC2, X1) still sees the binder's write. `MemberData` is declared
inside the parser's partial class today (`XSharpParserCode.cs:436`); it moves to a top-level type in the same namespace (a
pure move, no member changes), so that fact signatures do not name the parser class that step 2+6 removes.
`MemVarFieldInfo` is top-level already.
(My call after review.) Moving the flag to the method symbol is a
separate item (new open item), because it changes when and where the flag lives.

### 5.5 The sequence-point switch (T6)

`CSharpSyntaxTree.GetXNodeSpan` chooses, by the parent's rule kind (25 `case` labels), whether a sequence point sits on
the node or on its parent context. This becomes one fact on the position family that returns the node whose position and
width the sequence point uses (as `IXParseTree`, of which the caller reads only the members of G1), implemented by the
moved switch. The spike's change to this method
(redirect to the parent's side object) is not part of this work.

### 5.6 Hard sites

The catalogue flags sites whose question depends on ANTLR's shape (section 6: parent checks, unbounded parent walks,
child-index access, wrapper unwrapping, the rule alternative chosen, token tests that answer a different question). They
are handled like all others: the shape-dependent code moves into the context implementation unchanged. Each such fact gets
a short comment saying what it really asks, so that the X# implementation in step 3 answers the question, not the shape.
The quirks among them are recorded as open items (anti-goals).

## 6. Approaches considered

| | Approach | Trade-off | Decision |
|---|---|---|---|
| A | Thin interface: start/stop token, parent and a node-kind enum on `IXParseTree` | small, but sites that read context fields keep their casts, parent walks stay shape-bound, the step-3 shape differences break them later | rejected |
| **B** | **Named facts on the syntax node, answered by the contexts now and by the X# side object later** | 40–60 facts to name; downstream knows no tree shape, the shape differences live in one place | **chosen by the user (2026-11-24)** |
| C | Facts stamped by the transformation onto the side object at lowering time | the binder never sees a tree, one source per fact; but it edits the 18.5K-line transformation, and some facts are asked lazily downstream | rejected for now; possible later for single facts |

## 7. Stages and verification

Two stages, each ending in its own commits and the full verification. Within a stage the plan may split by family.

1. **Position family and the general casts** (catalogue category G and the position-only uses of P/T sites, plus T6).
2. **All other families** (K, F, P, M, O), including the existing five facts moved behind `IXNodeFacts` and the E7 write.

Verification after each stage, all against the branch head before the stage:

| Check | Pass condition |
|---|---|
| Downstream reference check (G4) | a script over the scope of section 4 finds no `XSharpParserRuleContext`, `XSharpParser.*Context`/`XP.*Context`, context interface, `XRuleContext`, or `GetChild`/`Parent` walk over contexts (after stage 2; after stage 1 only for the sites of stage 1) |
| `XSharp.Core`, `/deterministic`, `/parser:antlr` and `/parser:xs` | DLL and PDB byte-identical to before |
| Compiler test suite, both modes | `LogBroken.Log` identical; `LogFixed.Log` identical after normalising printed memory addresses; the same failing tests |
| Runtime solution (`Runtime.slnx`), `/parser:antlr` | the same diagnostics; identical IL per assembly (`ilspycmd -il`; the solution build itself is not reproducible, OI-286) |
| External base A and B, `/parser:antlr` (Release build copies only) | the same diagnostics; identical IL per assembly |
| Bridge gate | `Bench --bridge-trees` gate 2 still PASS on the repo corpus (the bridge is untouched; this guards against accidental edits) |
| Compile time (not a gate) | `XSharp.Core`, cold `xsc`, 5 alternating runs before/after, P-cores: reported; a slowdown beyond the noise is investigated |

Facts on hot binder paths (Conversions V1–V3, OverloadResolution R2–R4) are computed on demand: a family value type does
not compute fields the site does not read (for example the FoxPro area name only when asked). (My call after review; there
is no explicit compile-time budget.)

## 8. Left to the builder

- The exact fact names, value types, property-versus-method choices and file layout (partial classes per context or one
  static switch class), within sections 5.1–5.3.
- The order of families inside stage 2 and how many commits.
- The form of the reference-check script (rg-based is enough) and where it lives (`docs/superpowers/` tooling or the
  session scratchpad; it must be re-runnable).
- Wording of the open items for the quirks and for moving `MemberData` to the symbols.

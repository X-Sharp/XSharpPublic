# Compiler Bridge Phase 2: Bridge Complete — Design

| | |
|---|---|
| **Status** | Part A done (report §11); decision §4: (b) (user, 2026-11-22); part B done (report §12); part C moves to phase 4 |
| **Date** | 2026-11-22 |
| **Parent** | `2026-11-22-compiler-bridge-prototype-report.md` §4, §6, §10; study `2026-11-22-compiler-front-end-study.md` §6.1 phase 2 |
| **Open items** | OI-282 |

## 1. Intent

After phase 3 every bridged unit is identical to ANTLR's tree. Phase 2 makes the bridge complete (no not-bridged units on any
corpus), makes the tree-equality check a standing gate (gate 2 of study §5.2), and gives the bridge the shape it needs inside the
compiler (phase 4: a switch in `XSharpLanguageParser`).

## 2. Parts

**A. The not-bridged list** (report §4; in-scope units per kind over all corpora): tuple types 121, anonymous types `CLASS {...}` 93,
bracketed-string attributes 56 and array ranks 31, VO `DECLARE` in a class 33, tuple expressions 27, declaration expressions 24,
anonymous methods 18, `GLOBAL::` in expressions 18, element access as a type 6, late-bound member names 3, event accessors 4, and
singletons. Same method as the prototype: a builder per form from the grammar, the runner as the judge, any new difference class
recorded. Goal: 0 not-bridged units on the repo corpus, the fixtures and both external bases (a form ANTLR rejects stays out: such
files are syntax errors).

**B. Gate 2 in the Diff runner**: the tree-equality runner next to oracle C1 (`XSharpSyntax.Diff --gate`), with the allowlist of
phase 3, failing on any different or not-bridged unit; external bases with `--corpus-root` as today.

**C. A bridge for the compiler**: a walk over the green tree with the original token index on the green token (no red tree, no
token map: about −30 % of the bridge cost, report §5.1), in the assembly the compiler will call it from.

## 3. Constraints

As before: the compiler path stays untouched until phase 4; IDE gates green; CRLF/BOM; no "CSharp" in new identifiers.

## 4. Decision for the user (parts B and C): where the bridge lives

The compiler needs the bridge inside `XSharp.CodeAnalysis` (phase 4), and the Diff runner has no access to its internals today.

- **(a) Move the bridge into `XSharpCodeAnalysis/XSharpSyntax/Bridge` now** (internal, not called by the compiler yet); the runner
  reaches it through `XSharp.Syntax.Ide` (which has InternalsVisibleTo) or one new InternalsVisibleTo line for `XSharp.Syntax.Diff`.
  Recommended: one place for phase 4, the green-tree version is written once.
- **(b) Keep it in the Bench tool** until phase 4; gate 2 as a Bench command with its own baseline. No change to the shipped
  assemblies now; the move and the green rewrite happen in phase 4.

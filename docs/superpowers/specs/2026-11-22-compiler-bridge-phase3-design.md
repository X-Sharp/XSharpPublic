# Compiler Bridge Phase 3: Tree-Shape Fixes in the New Parser — Design

| | |
|---|---|
| **Status** | Approved by the user 2026-11-22 with decision §4 (d); done 2026-11-22 (report `2026-11-22-compiler-bridge-prototype-report.md` §10) |
| **Date** | 2026-11-22 |
| **Parent** | `2026-11-22-compiler-bridge-prototype-report.md` (§3 difference classes, §6 phase 3), study `2026-11-22-compiler-front-end-study.md` §6.1 |
| **Branch** | `hpetriffer/compiler-bridge-prototype` (local) |
| **Open items** | OI-280 (D1, OI-051), OI-278 (D2), OI-050 (D3, D4), OI-279 (D5) |

## 1. Intent

The bridge prototype found five classes of tree-shape differences between the new parser's Compiler-mode tree and ANTLR's (16
units in ~826,000). Phase 3 makes the new parser build ANTLR's grouping so the bridged trees are identical on every corpus,
without breaking the IDE.

**Goal:** the tree-equality runner (`Bench --bridge-trees`) reports **0 different units** on the repo corpus, the fixtures and
both external bases (in scope and foreign dialects), apart from the D3/D4 units, which are allowlisted with their reason (§4).

**Constraints:** only the new parser (`XSharpCodeAnalysis/XSharpSyntax`) and its tests change; the compiler path (ANTLR,
transformation, binder) stays untouched. The IDE gates stay green: `XSharpSyntax.Tests`, the Diff gate (repo, base A, base B, with
oracle C1), the skim and parity checks where touched. The bridge prototype is a measuring tool; it changes only where a fix gives
the new tree a new shape it must map (D5).

**Non-goals:** the not-bridged list (phase 2, OI-282); syntax-error splits OI-040..046; OI-052 (no corpus case).

## 2. The fixes

| # | Class | Cause in the new parser | Fix |
|---|---|---|---|
| D1 | ALIAS right operand (OI-280/OI-051) | `->` is a postfix operator whose right side is a term with its postfix operators (`ParsePostfixExpression`, `case ALIAS`) | Follow XSharp.g4 `aliasExpression`: (a) left an identifier, `(identifier)` or `FIELD` and right an identifier not followed by `(` → the right side is the name alone (`aliasedField`); member accesses, calls, `++` after it apply to the whole alias expression; (b) right `&...` → the late-bound forms (the rest of the expression); (c) otherwise (`aliasedExpr`) the right side is `( expr )` when it starts with `(`, else the **whole rest of the expression** (lowest precedence, assignment included). The node stays a `BinaryExpression` with `->`. |
| D2 | Object vs collection initializer (OI-278) | `AreAllNamedMembersAt` counts only `( [ {` as brackets, so the commas of a generic argument list (`Dictionary<ValueTuple<a, b>, c>{}`) look like member separators | In the scan, skip a generic type with the existing speculative `ScanType` when an identifier is followed by `<` |
| D3 | `AWAIT` / `STACKALLOC` before `+ - ^ :` (OI-050, Ruling T5-2) | deliberate: these tokens keep the soft keyword a name | none: decision §4 (d) |
| D4 | Query clause keyword as a cast operand (OI-050, W5 Task 5) | deliberate: `IN (l) WHERE (c)` never casts | none: decision §4 (d) |
| D5 | Preprocessor date literal (OI-279) | `parserLiteralValue` is not modelled: `{^2023-03-23}` from a `#translate` is a literal array | New node `ParserLiteralExpressionSyntax` (Syntax.xml, kind, generator), parsed where `primary` is parsed: `{ ^ INT - INT - INT [INT [: INT [: INT]]] ... }` and `INT . INT . INT`, exactly the two alternatives of XSharp.g4 1304; the bridge maps it to `#parserLiteralExpression`. EXTENDING.md checklist (both modes, round trip, tests). |

## 3. Verification

1. Unit tests per fix in `XSharpSyntax.Tests` (both parse modes, round trip, the shape; the probes that pinned the old readings
   of D3/D4 are updated with the decision).
2. `Bench --bridge-trees` on repo, fixtures, base A, base B: 0 different units; `--bridge-selftest` unchanged.
3. IDE gates: `XSharpSyntax.Tests` green; Diff gate (repo, base A, base B, `--gate`) no new or changed lines (an expression
   reading does not reach entities, blocks or locals; a change there is a finding); oracle C1 unchanged.
4. Report: an addendum to the bridge prototype report (or a short phase-3 report) with the numbers; open items updated.

## 4. Decision for the user: D3 and D4

Both are readings the parser team chose on purpose against ANTLR, because ANTLR's reading is unexpected for the user (`await - 1`
awaits `-1`; `FROM c IN (list) WHERE (c:Id == 1)` casts `WHERE(...)` to `list`). The compiler reads them ANTLR's way today. Options:

- **(a) Follow ANTLR in both modes** (recommended): one reading; the editor shows what the compiler does (the code then fails to
  compile, or compiles to what ANTLR read), which is what an IDE parser should mirror. Simplest; the rulings and their probes
  change.
- **(b) Follow ANTLR in Compiler mode only**: keeps today's IDE reading, adds a mode check at two decision points; the IDE then
  shows a structure the compiler does not use.
- **(c) Keep both readings** (no change): the bridge cannot recover ANTLR's tree for these forms; they stay a known difference
  (rare: 3 fixture units, none in the real code bases), and the compiler switch would have to fall back to ANTLR for such files.
- **(d) Keep the new parser's reading and report ANTLR's as grammar bugs upstream** — **decided by the user 2026-11-22**. Checked
  with xsc 3.1: ANTLR's reading turns sensible code into a compile error in all three cases (`await := await + 1` in an ASYNC
  method: XS1061 'int' has no GetAwaiter; `? stackalloc + 1` with a local of that name: XS9113; `FROM c IN (list) WHERE (c:Id == 1)`:
  XS0103 'WHERE' does not exist, XS0305), never into different valid code. So the new parser's reading only changes code that does
  not compile today. The tree-equality runner gets an allowlist: a difference matching a D3/D4 entry (file glob, class, reason) is
  counted as *allowlisted*, not as different. An upstream item records the three ANTLR readings (with OI-060).

## 5. Order and effort

D2 (½ day), D1 (1–2 days incl. gates), D5 (1 day), D3/D4 per decision (½–1 day), gates and report (1 day): about 4–5 days,
inside the report's 5–12 PD.

# Compiler Bridge Prototype (Study Step 1): Report

| | |
|---|---|
| **Date** | 2026-11-22 |
| **Design / plan** | `2026-11-22-compiler-bridge-prototype-design.md`, `../plans/2026-11-22-compiler-bridge-prototype.md` |
| **Parent** | `2026-11-22-compiler-front-end-study.md` (option A', gate 2, phase 1 of §6.1) |
| **Branch** | `hpetriffer/compiler-bridge-prototype` (local, not pushed); code `13791381fa`, `4771646b9c` and the commit of this report |
| **Code** | `src/Compiler/src/Compiler/XSharpSyntax.Bench/Bridge/` (tooling only; compiler and new parser unchanged); from phase 4 (§13) the bridge is in `XSharpCodeAnalysis/XSharpSyntax/Bridge/` |
| **Time used** | about one day of the one-week timebox |

## 0. Summary

- **The tree shapes agree.** Within the bridged scope of the Core/VO/Vulcan files, **99.99 %** of the units (entities and class
  members) of the repo corpus are structurally identical to ANTLR's, **99.3 %** of the fixtures (written to probe edge cases),
  and **99.998 % / 99.9997 %** of the two external VO code bases (2 different units out of ~81,400 and out of ~670,700). In
  total **16 different units** in about 824,000, falling into **five classes**, all explained (§3).
- **The bridge covers nearly everything in Core/VO.** 99.9–99.96 % of the units are bridged (fixtures 96 %); the rest is a
  short list of rare constructs (tuples, anonymous types and methods, bracketed-string attributes, VO `DECLARE` in a class, ...;
  §4). Added after the go (§2.1): the FoxPro, XBase++ and Harbour forms; on the 196 foreign-dialect files of the repo and the
  fixtures 99.9 % of the units are bridged and 99.8 % of those identical; the 4 different units are D1 again, no new class.
- **The comparison is strict:** context class (the labeled alternative), children, token identity, `Start`/`Stop`, parents and
  every labeled field; a self test finds 100 % of 12,381 planted mutations (§1.3). Every file whose trees are identical has the
  same `ToStringTree()` too; no difference hides behind an equal `ToStringTree()`, and none was found only by the stricter check.
- **Cost:** the bridge as prototyped costs **2.6–2.9 times the new parse** (warm, single thread), so the cost checkpoint (bridge ≤ new parse) is **not met**. New parse plus bridge is still faster than ANTLR, but by 1.3–1.4x instead of the ~2.5x the study assumed. Even without the prototype overheads (red tree, token map) building the ANTLR contexts alone costs about twice the new parse (§5).
- **Go/no-go:** criteria 1 (≥ 95 % identical per corpus group), 2 (≥ 80 % bridged) and 3 (every class explained, fixable
  without harming the IDE gates) are met. The cost checkpoint is not met and cannot be: building ANTLR's context objects alone
  costs 1.7–1.9 times the new parse (§5.1); the achievable parse step is 1.5–1.75 times faster than ANTLR. Recommendation (§7):
  go on the structural benefits, not on speed.
- **Later phases (§10–§13):** phases 3 and 2 made every unit of every corpus bridged and identical (three allowlisted readings);
  phase 4 put the bridge into the compiler behind `/parser:xs` (default ANTLR). The green-tree bridge of phase 4 reaches the floor,
  and the parse step becomes 1.9–2.0 times faster than ANTLR (§13); `XSharp.Core` compiles 14–15 % faster, byte-identical.

## 1. What was built

### 1.1 Pipeline per file (spec §5.1)

Lex and preprocess once (a copy of `XsOracle.Preprocess`), ANTLR `source()` as the compiler runs it (SLL, LL after
`ParseCanceledException`) keeping its tree, `XsSyntaxTree.ParseTokens(..., XsParseMode.Compiler, pragmaOptions)` on the same
token list, then the token map, the bridge and the comparison. Files where either parser reports a syntax error are skipped
(counted), as are files whose preprocessing throws (OI-252: a bare `#line`, one fixture).

### 1.2 The bridge (`ContextBridge*.cs`, ~4,700 lines with the token map)

- Walks the new red tree in token order with a cursor, as the generated parser consumes the stream: a context's `Start` is the
  token at the cursor when it is entered (`LT(1)`), its `Stop` the token before the cursor when it is left (`LT(-1)`), so empty
  rules (`vodummyclauses`, an empty `statementBlock`) get ANTLR's values. Contexts are created with the generated constructors
  (labeled alternatives over their base context, as the generated parser does), added to the parent, labeled fields and list
  labels set as the generated rule methods set them (including the implicit `_expression`/`_tsetNNN` fields and rule arguments
  such as `condBlock[$i].st` and `memvar[$T].T`).
- Terminals: `ParserRuleContext.AddChild(IToken)` over the **original** `XSharpToken` of the preprocessed stream, i.e. a
  `TerminalNodeImpl`, which is what ANTLR builds (not `XTerminalNodeImpl`; the transformation wraps tokens itself where needed).
- 193 of the 327 generated context classes are built directly, plus the modifier lists. Not built: the FoxPro/XBase++ forms,
  `script`/`macroScript`, and the constructs of §4.
- A construct without a builder throws; its unit (entity or class member) becomes a marker covering its tokens and is counted as
  *not bridged*, never as a difference.

**Bridge rules that encode an ANTLR reading.** The new tree is more uniform than ANTLR's; the bridge reconstructs ANTLR's choice
from the new tree's shape and the token kinds alone, deterministically and locally. These rules are the part of the bridge that
must follow the grammar (study risk S2) and are listed for phase 2:

| New tree | ANTLR context the bridge builds |
|---|---|
| a call whose callee is a keyword: `TYPEOF`/`SIZEOF`/`DEFAULT`/`NULL(...)`, `IIF`/`IF(,,)`, `_AND`.., `CHECKED`/`UNCHECKED`, `PTR(t, e)`, `__CASTCLASS`, a native or xBase type with one argument or `_CAST` (`INT(x)`, `DWORD(_CAST, x)`), `ARRAY`/`DATE`/`DATETIME(...)` | `typeOfExpression`, `iifExpression`, `intrinsicExpression`, `checkedExpression`, `voCastPtrExpression`, `voCastExpression`, `voConversionExpression`, `xFunctionExpression` |
| a type written as an expression (the argument of `TYPEOF`, the type of `T{...}`) | `datatype` / `typeName` / `name` |
| `T{obj, @f()}` | `delegateCtorCall` |
| `->` as a binary operator | `aliasedMemvar` / `aliasedField` (`a->f`, `(a)->f`, `_FIELD->[a->]f`) / `aliasedExpr`, chosen by the operand shapes |
| `QualifiedName` in an expression (`System.Array.IndexOf<T>`) | an `accessMember` chain over a `nameExpression` |
| `FOR i = 1 TO ...` (`=`) | `AssignExpr` = a comparison (`binaryExpression`): `=` is no assignment operator in ANTLR's `expression` |
| the first body statement `SUPER(...)`/`SELF(...)` of a constructor | `constructorchain` |
| `Foo()` / `T{}` (no arguments) | an `argumentList` with one empty `namedArgument` |
| identifier tokens (ID, `keywordsoft`, type keywords where `AllowTypeAsNumber` is false) | `identifier` with the `keywordsoft`/`nativeType`/`xbaseType` child; type keywords as expressions: `usualTypeNameExpression` |
| one merged token: `>>` (RSHIFT) for `> >`, `][` / `] [` (RBRKT) for `] [` | two terminals (`Op=GT Gt=GT`, `RBRKT LBRKT` in `arraysub`) |
| zero-width `OmittedExpressionToken` (`{1,,2}`) | nothing (an empty `arrayElement`) |

### 1.3 The comparison (`TreeCompare.cs`) and its self test

Units are the entities and the class members of both trees, matched by their token range; a container (class, namespace) is a
unit of its own with its child units compared as boundaries only. Two units are equal when, node by node, the context classes
are the same type (the labeled-alternative subclass, not just the rule name), the children have the same count and order,
terminals hold the same token object and node type, `Start` and `Stop` are the same token objects, parents correspond, and every
labeled field of the generated class (token, context, list of either) points to the corresponding node or token.
`invokingState` (an ATN state number) and `OuterAlternative` are not compared; the transformation does not read them.
`ToStringTree()` of the whole file is recorded besides.

`--bridge-selftest` (Core runtime, 71 files): ANTLR's tree against itself is identical; on every identical unit four mutations of
the bridged tree are planted and reverted one by one: a labeled field set to null (3,172 tried, 3,172 found), `Stop` moved
(3,172/3,172), the last child removed (3,172/3,172), a terminal over another token (2,865/2,865).

### 1.4 Corpora

As the diff tool uses them (`LexParityCheck.CorpusList/FixtureList/FolderList`): the repo corpus (`src/CompilerTests/Applications`,
`src/Runtime`, dialect and options per project), the fixtures (`IdeFixtures`, `FoxFixtures`), and the `.prg` files the projects
of base A and base B compile (with their projects' options, `NoStdDefs` where set). The main metric counts the Core, VO and
Vulcan files ("in scope"); FoxPro, XBase++ and Harbour files are reported apart.

## 2. Results

Units without the not-bridged ones are the "bridged scope". (Blank-line units, ANTLR's `entity: eos`, do not occur: the lexer
emits no EOS for empty lines.)

| Corpus (in scope) | Files compared | Skipped (syntax error / pp) | Units | Bridged | Identical (of bridged) | Different units | Files identical / fully bridged |
|---|---:|---:|---:|---:|---:|---:|---:|
| Repo | 2,158 | 30 / 0 | 71,409 | 99.96 % | **99.99 %** | 5 | 2,134 / 2,139 |
| Fixtures | 55 | 22 / 1 | 454 | 96.04 % | **99.31 %** | 3 | 43 / 45 |
| Base A | 4,221 | 0 / 0 | 81,488 | 99.90 % | **99.998 %** | 2 | 4,188 / 4,188 |
| Base B | 45,802 | 0 / 0 | 671,060 | 99.95 % | **99.9997 %** | 2 | 45,642 / 45,642 |

Foreign dialects: first not bridged by design; bridged after the user's go (§2.1).

Unit kinds (base A, in scope): methods 28,797 (2 different, 52 not bridged), defines 18,247, fields 14,122, class headers 4,276,
constructors 3,983, properties 2,334, `USING` 2,236, functions 1,532, `_DLL` 703, globals 398, namespaces 220, interfaces 83, and
fewer destructors, global attributes, `VOSTRUCT`s, enums, delegates and nested types; all identical except the 2 methods.

### 2.1 Foreign dialects (FoxPro, XBase++, Harbour; added 2026-11-22 after the go)

After the user's go ("weiter") the first step named in §7 was done: the bridge now covers `foxsource` (file-wide `PUBLIC`/`MEMVAR`
lines, the main program, the entities), FoxPro `DEFINE CLASS` with all its member forms (fields, field initializers, methods with
`HELPSTRING`/`THISACCESS`, `IMPLEMENTS`, `ADD OBJECT`, `DIMENSION`/PEM attributes, constructors, destructors), FoxPro `DECLARE ... IN`,
the FoxPro statements (`LPARAMETERS`, `PUBLIC`/`PRIVATE`/`PARAMETERS`, `DIMENSION`, `= expr`, `\ text`), `LOCAL a(n)`, the XBase++
class (visibility sections, `VAR`, `METHOD` declarations, `ACCESS`/`ASSIGN METHOD`, `INLINE METHOD`) and `METHOD Class:Name`. One more
bridge rule: a statement that is only an EOS (the preprocessor leaves one after `TEXT ... ENDTEXT` and some UDCs; the new tree has an
`UdcStatement` without tokens) belongs to the `eos: EOS+` of the statement before it in ANTLR's tree. Two more ANTLR choices encoded:
an empty `xppisin` when a single XBase++ `VAR`/`METHOD` name has neither `IS`/`IN` nor a list (both alternatives of the block match
empty; ANTLR takes the first).

| Corpus (foreign dialects) | Files compared | Units | Bridged | Identical (of bridged) | Different units |
|---|---:|---:|---:|---:|---:|
| Repo (138 FoxPro, 32 XBase++, 4 Harbour) | 174 | 1,719 | 99.94 % | **99.77 %** | 4 |
| Fox fixtures | 22 | 99 | 100 % | **100 %** | 0 |

The 4 different units are all class D1 (ALIAS right operand), in two further forms: `fox3test->fld1.Length` and `m->Foo.Bar`
(ANTLR `(a->f).Length`, the new parser `a->(f.Length)`), `m->a:Redim(5, 2)` (ANTLR `(m->a):Redim(...)`), and the
`FoxAlias -> AllTrim(...) == "ZXC"` of §3. No new difference class. The self test over the FoxPro runtime files (206 files) found
19,555 of 19,555 planted mutations. The foreign-dialect corpus is small (no external FoxPro or XBase++ code base was available), so
this lowers the uncertainty rather than closing it.

## 3. Difference classes

All 16 different units, by class. Every class is a reading of the new parser, not a bridge limitation: the new tree groups the
tokens differently, so no local bridge rule can recover ANTLR's tree.

| # | Class | Units (repo / fixtures / A / B) | Known as | Example | Judgement |
|---|---|---|---|---|---|
| D1 | ALIAS right operand extent | 4 / 0 / 0 / 0 (+ 4 FoxPro, §2.1) | OI-051 family, now OI-280 | `alias->RecNo() == 1` (ANTLR `alias->(RecNo() == 1)`), `(SELF:cAlias)->row := "def"` (ANTLR `(e)->(row := ...)`), `test->nfield ++` (ANTLR `(test->nfield)++`) | Fixable in the new parser: give `->` ANTLR's two shapes (a field primary for `id->id`, `(a)->id`, `_FIELD->`; otherwise the rest of the expression). No IDE reading depends on it. |
| D2 | Object vs collection initializer | 0 / 0 / 2 / 2 | new, OI-278 | `T{}{ A := x, B := Dictionary<ValueTuple<a, b>, c>{} }` | A look-ahead bug in the new parser (the named-member scan and generic argument lists); fixing it also corrects the IDE tree. |
| D3 | Soft keyword before `+`/`-`: operator or name | 0 / 2 / 0 / 0 | OI-050 (Ruling T5-2) | `await := await + AWAIT x`, `? stackalloc + 1`: ANTLR reads `AWAIT (+ ...)`, `STACKALLOC (+ 1)` | A deliberate IDE reading. For the compiler the ANTLR reading is needed; either the new parser follows ANTLR in Compiler mode only (a mode switch at one decision point) or ANTLR's reading everywhere (the code is nonsense either way: it does not compile). |
| D4 | Query clause keyword as cast operand | 0 / 1 / 0 / 0 | OI-050 | `FROM c IN (list) WHERE (c:Id == 1) SELECT ...`: ANTLR reads `(list) WHERE(...)` as a cast | As D3: deliberate; Compiler mode would follow ANTLR (ANTLR's reading is wrong for the user but it is what the compiler does today; OI-060 is the upstream relative). |
| D5 | Preprocessor date literal | 1 / 0 / 0 / 0 | new, OI-279 | `{^2023-03-23}` from a `#translate` | Not modelled in the new parser (`parserLiteralValue`); one node kind, a few lines. |

Not observed in any corpus: OI-052 (`f(o:a < b, c > (d))`). OI-053 (WITH): the WITH units of the repo and the fixtures are
identical (the probe forms of OI-053 were not run). OI-040..046 are syntax-error splits (ANTLR ok, new parser error); such files
are skipped here and are counted by oracle C1, which reports 0 for the corpora.

Other findings: the new parser merges `> >` into RSHIFT and `] [` into one RBRKT token, and synthesizes a zero-width
`OmittedExpressionToken`; the token map handles all three (no file fails the map). One IDE fixture, `oi130_names.prg` (VO), is a
C1 split the other way (ANTLR error, new parser ok); the diff tool does not run the oracle on the IDE fixtures, so it was not
seen before; not analysed here (OI-281).

## 4. Not bridged yet

In scope, all corpora together, by kind (units): tuple types 121 (`TUPLE(...)`, `(a AS INT, ...)`), anonymous types `CLASS {...}`
93, bracketed-string attributes `[...]` as one token 56 and array ranks 31, VO `DECLARE ACCESS/METHOD` inside a class 33, tuple
expressions 27, declaration expressions (`OUT VAR (a, b)`, deconstruction) 24, anonymous methods `DELEGATE (...) {...}` 18,
`GLOBAL::` names in expressions 18, event accessors 4, a `UdcStatement` in Compiler mode 5, element access as a type
(`TYPEOF(X[])`) 6, a late-bound member name (`o:&name`) as a simple name 3, a keyword call form 2, a late-bound alias
field `a->&f` 1, a name prefix on a `VOSTRUCT` 1.
Foreign dialects after §2.1: one unit (a late-bound member name as a simple name).

## 5. Cost

Warm, single thread, pinned to the P-cores, in-scope files only. `--bridge-trees --runs 3`: one warm-up pass, then the median of
three passes per file, summed per corpus. The bridge time includes the token map. ANTLR is the compiler's run (SLL, LL fallback).

| Corpus | Files | ANTLR | New parse | Bridge (token map) | Bridge / new | (New + bridge) / ANTLR |
|---|---:|---:|---:|---:|---:|---:|
| Repo | 2,158 | 2,132 ms | 472 ms | 1,210 ms (337) | 2.6 | 0.79 |
| Base A | 4,221 | 4,679 ms | 848 ms | 2,427 ms (599) | 2.9 | 0.70 |

Base B was not timed single-threaded (the parallel pass of §2 shows the same ratio: new 146 s, bridge 359 s over 16 threads).

Where the bridge's time goes (`--bridge-cost`, a separate run: medians of three passes, same files; absolute values somewhat
higher than above because the run parses every file twice):

| Corpus | ANTLR | New parse | Red-tree walk alone | Token map (incl. the red tree) | Bridge incl. token map | Contexts alone (bridge − map) |
|---|---:|---:|---:|---:|---:|---:|
| Repo | 2,547 | 536 | 219 | 745 | 1,767 | ~1,020 (1.9 × new) |
| Base A | 6,305 | 1,344 | 574 | 792 | 3,830 | ~3,040 (2.3 × new) |

Readings:

- The token map and the red tree are prototype costs: a production bridge would carry the original token index on the green token
  (`XsTokenAdapter.Convert` creates the green tokens from the same list) and walk the green tree in order; together about 30 % of
  the bridge.
- What stays is building the contexts: the same objects ANTLR builds during its parse (the context, its children list, the list
  labels' lists from the generated field initializers, the terminal nodes). That is about twice the new parse in this prototype. It
  is not profiled yet; the prototype also pays for reflection in the modifier lists, closures in the unit handling and the
  red-node property accessors.
- So the study's premise "bridge ≤ new parse" (study §4.1) does not hold as prototyped; the parse step would get 1.3–1.4x faster,
  not ~2.5x. On the study's front-end shares (ANTLR 35–70 % of the warm front end) that is roughly −10 % (repo) to −20 % (external
  bases) of the front end instead of −25..30 % / −50 %, and correspondingly less of the 5–15 % build-time gain (study §0).
- Optimisation potential not tried: a green-tree walk without token map (−30 %), no reflection, and possibly lazily created context
  lists; whether the contexts can get below the new parse time is open. (Answered in §5.1.)

### 5.1 The floor: building ANTLR's contexts at all (user decision B, 2026-11-22)

After the checkpoint the user chose option B: find out whether the context building can get below the new parse. Measured with
`--bridge-cost` (same method as above; medians of three passes): the **clone floor** rebuilds ANTLR's own tree with the same
generated context classes and constructors, children, terminals, `Start`/`Stop` — no logic, no fields, no lookups. Any bridge,
however written, builds at least these objects; ANTLR's parse builds them too.

| Corpus | ANTLR | New parse | Bridge incl. token map | Token map (incl. red tree) | Bridge without it | **Clone floor** | Floor / new parse |
|---|---:|---:|---:|---:|---:|---:|---:|
| Repo | 2,592 ms | 465 ms | 1,354 ms | 336 ms | 1,018 ms | **902 ms** | **1.9** |
| Base A | 6,237 ms | 1,309 ms | 4,300 ms | 1,547 ms | 2,753 ms | **2,269 ms** | **1.7** |

Allocation (repo, per pass): new parse 339 MB, bridge 1,047 MB, clone floor 842 MB. Per pass the repo's ANTLR trees hold 3.6 M
contexts, 2.0 M terminal nodes and **4.1 M label lists** (the `IList<...> _X = new List<...>()` field initializers of the
generated classes, nearly all empty), besides every context's `children` list (base A: 11.5 M contexts, 5.8 M terminals, 12.8 M
label lists).

Readings:

- **"Bridge ≤ new parse" is unreachable with the generated context classes**: the objects alone cost 1.7–1.9 times the new parse.
  The checkpoint asked for something the target representation does not allow; the study's §4.1 estimate overlooked that the
  ANTLR tree is about 2.5 times the new tree's allocation.
- The bridge's own logic is close to the floor: 13 % (repo) and 21 % (base A) above it once the token map and the red tree are
  taken out. A green-tree bridge (OI-282) would land at about "bridge without it"; it was not built, as its result is predictable to
  ±10 % from this table.
- **Achievable parse step:** new parse + bridge ≈ 0.57 (repo) / 0.65 (base A) of ANTLR's time, i.e. **1.5–1.75 times faster**
  (at the floor 0.53 / 0.57, ~1.8x). The study assumed ~2.5x. The build-time gain of the study (§0: 5–15 % per project) scales to
  roughly **3–10 % per project**.
- The floor itself can only shrink by changing the generated context classes (lazy label lists, children lists without spare
  capacity: a template change of the ANTLR code generator, i.e. a product change). It would speed up ANTLR's own parse as well;
  the 4.1 M empty label lists are about 130 MB of the 842 MB.
- **Correction (2026-11-23, OI-283):** the label-list count includes the `children` field every context inherits; real label
  lists are about 0.42 M per repo pass (~13 MB). Lazily created label lists, measured, save 13 MB (repo) and 29 MB (base A) of
  the clone floor and nothing measurable in time. The floor is the contexts and their `children` lists (OI-288).

## 6. Effort to close the gaps (refines study §6.1 phases 2 and 3)

The prototype took about one day for a bridge that covers 99.9 % of the Core/VO units and a runner with a strict comparison, a
self test and per-corpus reports; much of the grammar mapping turned out to be mechanical once the cursor model (§1.2) was in
place.

| Phase | Study estimate | Refined | What is left |
|---|---:|---:|---|
| 2 Bridge complete | 20–35 PD | **7–13 PD** | the §4 list (tuples, anonymous types and methods, declaration expressions, bracketed strings, VO `DECLARE`, `GLOBAL::`, event accessors; ~3–5 PD); the FoxPro, XBase++ and Harbour forms (done in §2.1 in a few hours; what is left are forms the corpora do not contain, ~1–3 PD); move the runner into `XSharpSyntax.Diff` as gate 2 next to the oracle, with baseline and allowlist (~2–3 PD); bridge over the green tree with the original token index carried on the green token (cost, §5; ~1–2 PD) |
| 3 Fix tree-shape differences | 15–40 PD | **5–12 PD** (+ 2–5 reserve) | D1 (2–4 PD incl. IDE gate runs), D2 (1–2), D5 (1), D3/D4 as a Compiler-mode reading at two decision points (1–3); the foreign dialects showed no further class (§2.1); a reserve of 2–5 PD for forms outside the corpora |

Phases 4–6 of the study (switch and fallback, verification build-out, opt-in release) are not touched by this measurement. The
total of the study's A' estimate (75–130 PD) becomes roughly **55–85 PD**.

## 7. Go / no-go

| Criterion (spec §6, confirmed 2026-11-22) | Result |
|---|---|
| 1. ≥ 95 % identical units within the bridged scope, per corpus group | **Met**: 99.99 / 99.31 / 99.998 / 99.9997 % |
| 2. ≥ 80 % of the Core/VO units bridged | **Met**: 99.96 / 96.0 / 99.90 / 99.95 % |
| 3. Every difference class explained and judged fixable without harming the IDE gates | **Met**: five classes (§3); two are new-parser bugs whose fix helps the IDE (D2, D5), one an ALIAS precedence choice without IDE relevance (D1), two deliberate IDE readings (D3, D4) that a Compiler-mode decision can resolve |
| Checkpoint: token map holds; bridge cost ≤ new parse | Token map: holds on every valid file. Cost: **not met** (bridge 2.6–2.9 × the new parse); asked the user, who chose option B (§5.1): the floor of any bridge is 1.7–1.9 × the new parse, so the checkpoint is unreachable; achievable parse step 1.5–1.75 × faster than ANTLR |

**Shape: go.** The decisive unknown of the study — how far the new parser's tree deviates from ANTLR's — is answered: 16 different
units in about 824,000 in-scope units, five classes, all fixable, two of them new-parser bugs that also affect the IDE.

**Speed: measured, smaller than assumed.** Options after the checkpoint: (a) accept the smaller gain and decide on the
structural benefits; (b) find out whether the context building can get below the new parse; (c) stop on speed grounds (C3).
The user chose (b); §5.1 answers it: no — the context objects alone cost 1.7–1.9 times the new parse, the bridge is within
13–21 % of that floor, and the achievable parse step is 1.5–1.75 times faster than ANTLR (study: ~2.5x), about 3–10 % of a
project build.

**Recommendation: go to phase 2 on the structural benefits, not on speed** — provided the X# developers want one recognizer for
IDE and compiler and the compiler's semantics in the editor (study §8, §10): the shape risk (study S1), which decided the
study's recommendation, is gone for Core/VO; the speed gain is real but modest. If speed was the main reason, stop (C3); the
tree-equality runner of this prototype then stays useful as a guard that keeps the IDE parser's trees in step with the
compiler's. The user decided "go" (2026-11-22); the foreign dialects were measured first (§2.1) and show no new difference class.

## 8. Open items

New: OI-278 (D2), OI-279 (D5), OI-280 (D1, the measured OI-051 forms), OI-281 (the C1 split in `oi130_names.prg`), OI-282
(phase 2 of the bridge: the §4 list, foreign dialects, gate 2 in the Diff runner, a bridge over the green tree), OI-283
(lighter generated context objects). Notes added to
OI-050 (D3, D4, STACKALLOC), OI-051 and OI-053.

## 9. Method notes

- All runs: Release build of the Bench tool (`--bridge-trees`, `--bridge-selftest`, `--bridge-cost`), .NET 9, pinned to the
  P-cores (mask `0xFFFF`, EcoQoS off). The comparison runs use 16 worker threads (256 MB stacks); their times are not used. Timing
  runs are single-threaded (§5).
- External bases: outputs only in the session scratchpad; this report gives counts and anonymized examples.
- The comparison skips files with a syntax error in either parser; the verdicts themselves are oracle C1's subject.

## 10. Phase 3 (2026-11-22): the differences fixed

Spec and plan: `2026-11-22-compiler-bridge-phase3-design.md`, `../plans/2026-11-22-compiler-bridge-phase3.md`; code `060b359825`
(parser), `b06dfa5403` (bridge, allowlist).

| Class | Change in the new parser | Result |
|---|---|---|
| D1 ALIAS (OI-280) | `->` takes the right side of XSharp.g4 `aliasExpression`: the name alone for `id->id`, `(id)->id`, `FIELD->[a->]id` (what follows applies to the whole), `( expr )` or the whole rest of the expression otherwise | fixed |
| D2 initializer (OI-278) | the named-member scan skips a generic argument list by the same rule that makes a name in an expression generic | fixed |
| D5 date literal (OI-279) | new `ParserLiteralExpressionSyntax` (XSharp.g4 `parserLiteralValue`, both forms), mapped to `#parserLiteralExpression` | fixed |
| D3, D4 (OI-050) | none: user decision (d), the new readings stay; ANTLR's turn sensible code into compile errors (checked with xsc 3.1), upstream item OI-284 | allowlisted (3 fixture units, `bridge-allowlist.json`) |

Tree equality after phase 3 (`--bridge-trees`, the same corpora as §2):

| Corpus | Units | Bridged | Identical | Different | Allowlisted |
|---|---:|---:|---:|---:|---:|
| Repo, in scope | 71,409 | 71,388 | 71,388 | **0** | 0 |
| Repo, foreign dialects | 1,719 | 1,718 | 1,718 | **0** | 0 |
| Fixtures, in scope | 454 | 436 | 433 | **0** | 3 |
| Fox fixtures | 99 | 99 | 99 | **0** | 0 |
| Base A | 81,488 | 81,408 | 81,408 | **0** | 0 |
| Base B | 671,060 | 670,741 | 670,741 | **0** | 0 |

Every bridged unit of every corpus is identical to ANTLR's tree, except the three allowlisted D3/D4 units. Skipped files
(syntax errors) are unchanged (repo 30, fixtures 22).

IDE gates: `XSharpSyntax.Tests` 17,623 passed, 0 failed, 1 skipped (new tests in `ParserMemberAccessTests` and
`ParserInitializerTests`). Diff gate PASS on the repo (baseline: new 0, changed 0, fixed 0; oracle C1 0 disagreements), base A and
base B (in scope U 0, M only `xsparser:*`, V 0; baseline new 0, changed 0). Both external runs report the same one fixed entry
(a local `printerName` in a property initializer lambda) and stale files; a run with the parser before phase 3 reports the same
fixed entry, so it is a stale external baseline, not a change of phase 3. The bridge self test is unchanged (all mutations found).

## 11. Phase 2, part A (2026-11-22): the bridge complete

Spec: `2026-11-22-compiler-bridge-phase2-design.md`; code `c24aed26d9` (and the `DATE(_CAST, x)` rule in the same commit). Added:
tuple types and expressions, anonymous types `CLASS {...}`, anonymous methods `DELEGATE (...) {...}`, deconstruction
(`VAR (a, b) := ...`, `LOCAL (a AS INT, ...) := ...`: an assignment to a declaration expression in the new tree,
`#varLocalDesignation` / `#typeLocalDesignation` in ANTLR's), `GLOBAL::` names in expressions (`#typeExpression` with the whole dotted
name), late-bound members `o:&name` / `o:&(expr)` (`#accessMemberLate`) and fields `a->&f` (`#aliasedFieldLate`), types written as
element accesses (`TYPEOF(INT[])`), bracketed-string attributes and array ranks, VO `DECLARE` in a class, event accessors (line and
block forms), a name prefix on `VOSTRUCT`/`UNION`, and `DATE(_CAST, x)` (`#voCastExpression`: the expression list of
`xFunctionExpression` cannot take `_CAST`).

| Corpus | Units | Bridged | Identical | Different | Allowlisted |
|---|---:|---:|---:|---:|---:|
| Repo (all dialects) | 73,128 | 73,128 | 73,128 | 0 | 0 |
| Fixtures (all dialects) | 553 | 553 | 550 | 0 | 3 |
| Base A | 81,488 | 81,488 | 81,488 | 0 | 0 |
| Base B | 671,060 | 671,060 | 671,060 | 0 | 0 |

**Every unit of every corpus is bridged, and every bridged tree equals ANTLR's**, except the three allowlisted D3/D4 units.
Self test over the whole repo corpus (2,332 files): ANTLR against itself identical, 275,608 of 275,608 planted mutations found.
No new difference class. Parts B (gate 2 in the Diff runner) and C (a green-tree bridge for the compiler) wait for the decision of
the phase 2 spec §4.

## 12. Phase 2, part B (2026-11-22): gate 2

User decision (phase 2 spec §4): **(b)**, the bridge stays in the Bench tool until phase 4 is decided; gate 2 is a Bench command
next to the parity gates. `--bridge-trees <corpus|fixtures|folder> --gate [--baseline <tsv>] [--update-baseline]`
(`BridgeGate.cs`): it fails on any different or not-bridged unit (all dialects), a crash or token-map failure, and on a change of
the not-compared files (syntax error, preprocessor failure) against the baseline, so no file leaves the comparison unnoticed. The
known readings of decision (d) are in `bridge-allowlist.json`. Baselines: `bridge-baseline-corpus.tsv` (30 files) and
`bridge-baseline-fixtures.tsv` (23) in the repository, the external ones (0 files each) outside it. EXTENDING.md §8.1 and the
checklist name the gate.

| Corpus | Units | Different | Not bridged | Allowlisted | Not compared | Gate |
|---|---:|---:|---:|---:|---:|---|
| Repo | 73,128 | 0 | 0 | 0 | 30 | PASS |
| Fixtures | 553 | 0 | 0 | 3 | 23 | PASS |
| Base A | 81,488 | 0 | 0 | 0 | 0 | PASS |
| Base B | 671,060 | 0 | 0 | 0 | 0 | PASS |

Negative check: the fixtures without the allowlist fail the gate (3 different units, exit code 1). Part C (a green-tree bridge
inside `XSharp.CodeAnalysis`) moves to phase 4, with the move of the bridge (OI-282).

## 13. Phase 4 (2026-11-22): the compiler switch

Spec: `2026-11-22-compiler-bridge-phase4-design.md` (approved). The branch is merged only after the X# developers' go (user,
2026-11-22); the default stays ANTLR, and with it no new code runs.

What changed:

- **The bridge moved into `XSharp.CodeAnalysis`** (`XSharpSyntax/Bridge/`, namespace `XSharp.Syntax.Bridge`, internal; `5ff33e9ad5`).
  The runner, the allowlist and gate 2 stay in the Bench tool.
- **The switch** (`46255be9e0`): the hidden option `/parser:antlr|xs|xs-verify` and the environment variable `XSHARP_PARSER` (the
  option wins). `XSharpLanguageParser` hands the preprocessed tokens to `CompilerBridge.TryParse` for `source`/`foxsource`; it falls
  back to the ANTLR parse of the file when the new parser reports a diagnostic (syntax errors keep ANTLR's messages), when the tree's
  tokens differ from the stream's, when a unit is not bridged, or on any exception (also too deep nesting). A fallback is reported
  with `/verbose`. `xs-verify` parses with both, uses ANTLR's tree and reports a difference (gate 2's comparison, root and units).
- **Part C, the green-tree bridge** (OI-282): the bridge walks the green tree; there is no red tree and no token map. A matched tree
  token is the stream token at the cursor, checked by kind (a merged RSHIFT matches the first of its two GT tokens);
  `StreamTokens` (the default-channel tokens and EOF) replaced `TokenMap`. A kind mismatch is a `TokenMismatchException` for the
  whole file (what was a token-map failure); a unit the bridge gives up on moves the cursor over its green tokens, a merged token
  counting two. The compiler parses with `XsSyntaxTree.ParseTokensGreen`, without the red root and the `ToFullString()` text of
  `ParseTokens`; a green root without the error mark (`XsParseDiagnostics.ErrorMark`) needs no diagnostics walk, with the mark the
  tree is built and its diagnostics decide (the missing EOS at the end of a file is marked but not reported).
- **Tests**: `CompilerBridgeTests` (merged tokens, no final line break, syntax error fallback, a not-bridged unit followed by an
  identical one, the mode switch); `FrontEnd` moved to `XSharpSyntax.Shared` (linked into Bench and Tests).

Verification (spec §4):

| Check | Result |
|---|---|
| Gate 2 with the moved bridge, and again with the green-tree bridge | all four corpora PASS with the numbers of §12; self test 275,608 of 275,608 mutations found |
| Compiler test suite (`runtests.cmd`), `XSHARP_PARSER` = antlr / xs / xs-verify | `LogFixed.Log` and `LogBroken.Log` identical in all three modes (apart from runtime addresses), with the red and again with the green-tree bridge (server stopped before each mode); `xs-verify` reports no tree difference and no fallback |
| `XSharp.Core` (71 files, `/deterministic`) with `/parser:antlr`, `xs`, `xs-verify` | byte-identical assemblies (hash `787AB560693E3640`); `xs-verify` reports no difference and no fallback |

Cost of part C (`--bridge-cost`, Release, single thread, medians of three passes; "before" is the red-tree bridge with token map,
repo measured in the same session, base A from §5.1):

| Corpus | ANTLR | `ParseTokens` (IDE entry) | Green parse | Bridge before | **Bridge (green)** | Clone floor | (Green parse + bridge) / ANTLR |
|---|---:|---:|---:|---:|---:|---:|---:|
| Repo | 2,779 ms | 577 ms | 409 ms | 1,559 ms | **988 ms** | 1,020 ms | **0.50 (2.0x faster)** |
| Base A | 6,607 ms | 1,274 ms | 927 ms | 4,300 ms | **2,613 ms** | 2,422 ms | **0.54 (1.9x faster)** |

Allocation per repo pass: green parse 277 MB, green bridge 903 MB (red bridge with map 1,053 MB), clone floor 842 MB.

Readings:

- The green-tree bridge is **at the floor** (repo within the run-to-run noise, base A 8 % above it); the bridge's own logic no
  longer costs anything worth optimising. The rest is the price of ANTLR's context objects (OI-283).
- The compiler's parse step is **1.9–2.0 times faster than ANTLR**, not 1.5–1.75 as estimated in §5.1: besides the token map and the
  red tree, the green parse drops the red root and the text that `ParseTokens` builds for the IDE (−29 %).
- Whole compiles of `XSharp.Core` (`xsc`, net472, output deleted before each run, P-cores): cold, a new process each time (5
  alternating runs, medians) **4.18 s → 3.57 s (−15 %)**; warm, one compiler server with `/parser:` per call (7 alternating runs
  after two warm-up runs) **0.80 s → 0.69 s (−14 %)**. The cold gain is the same with the red-tree bridge (4.14 → 3.55 s): a cold
  compile is dominated by JIT and ANTLR's start-up (ATN, empty DFA cache), not by the bridge.

Notes:

- The compiler server (`/shared`, which `runtests.cmd` uses) reads `XSHARP_PARSER` once, from its own environment at its start;
  a running server keeps its mode. `/parser:` works per call. Test runs per mode therefore stop the server first (OI-285).
- In this session the .NET 10.0.5 runtime folder was emptied by an outside update: the netcore part of the suite (120 tests) fails
  as a whole in every mode alike, an environmental failure unrelated to the switch. The framework part: 1,034 tests, 7 failed,
  2 runtime failures, in every mode alike.

### 13.1 Verification build-out (2026-11-23)

**The whole runtime** (`Runtime.slnx`, Release, `/t:Rebuild`, the development compiler through `XSHARPDEV`, compiler server and
MSBuild nodes restarted per run) with ANTLR, ANTLR again and the new parser:

| | ANTLR run 1 | ANTLR run 2 | New parser |
|---|---:|---:|---:|
| Wall time | 117 s | 119 s | 74 s |
| Errors (all pre-existing: missing .NET 4.7 reference assemblies, `XS1061` in `XSharp.Rdd.Tests`) | 10 | 10 | 10 |
| Diagnostics (errors and warnings, deduplicated) | 98 | 98 | 98, the same |

Of 171 outputs (assemblies and PDBs) 45 are identical in all three runs; the other 63 assemblies and their PDBs differ between the
two ANTLR runs exactly as against the new parser. The solution build itself is not reproducible (OI-286): for all 63 the IL
(`ilspycmd -il`) is identical, only MVID and PDB differ, and `XSharp.Core.xsproj` rebuilt alone is byte-identical with DLL and PDB in
every mode (ANTLR twice, new parser). The wall time is one run each, with a cold compiler server; it agrees with the parse step
being 1.9–2.0 times faster but is not a measurement.

**OI-285 done**: the MSBuild property `XSharpParser` reaches the compiler as `/parser:` (`Xsc.Parser`, both targets files), so a
build no longer depends on the environment of whichever build started the compiler server. Checked with an overlay of the
installed MsBuild folder (`_XSharpTasksDirectory`): `-p:XSharpParser=xs-verify` puts `/parser:xs-verify` on the command line, and the
server started without `XSHARP_PARSER` compiles with it; same assembly as without the property. The installed targets are unchanged
until a release ships them. The overlay reaches SDK-style projects only: classic `.xsproj` files load the installed
`XSharp.Build.dll`, so the external bases below get the mode through `XSHARP_PARSER` (a fresh compiler server per mode).

### 13.2 The external bases compiled whole (2026-11-23)

Both bases built as copies outside the user's working copies (Release|x86, whose outputs stay in the projects; the Debug builds of
both write into shared folders outside the tree), with the development compiler, each mode with a fresh compiler server and MSBuild
nodes: ANTLR, `xs-verify`, new parser.

| | X# compiles | Errors | Warnings | `xs-verify` reports | Assemblies | IL identical (ANTLR vs new parser) |
|---|---:|---:|---:|---:|---:|---:|
| Base A | 31 | 0 | 2, the same | nothing | 44 | 44 |
| Base B | 97 | 0 | 0 | nothing | 109 | 108 + 1 explained below |

Both bases build without `/deterministic` (classic projects), so the comparison is the IL (`ilspycmd -il`, MVID line removed); 12
assemblies of base B are byte-identical anyway. `xs-verify` reported neither a tree difference nor a fallback: every file of both
bases was parsed by the new parser and bridged to ANTLR's tree.

The one assembly of base B whose IL differs, differs between the two ANTLR-tree runs as well (ANTLR and `xs-verify`, which compiles
ANTLR's tree), and not between `xs-verify` and the new parser: two calls of a method with `[CallerLineNumber]` parameters, written
without arguments, get the line number 124 in one solution build and 392 in the next, while the calls are on lines 309 and 348 of a
358-line file; the project built alone gets 527 in six compiles (three per parser). A pre-existing compiler bug, independent of the
parser (OI-287). The method order (RVAs) of that assembly differs between runs too.

Wall times (one run each): base A 65 s (ANTLR), 92 s (`xs-verify`, both parsers), 69 s (new parser); base B 1,160 s (ANTLR, with
the first NuGet restore), 470 s (`xs-verify`), 289 s (new parser) - not comparable across the first run.

The cause of OI-287 was found with a 20-line repro (outside the repo): every call without arguments shares one static empty
argument list of the tree transformation, and Roslyn takes the caller line from its `(` token; X# 3.1 behaves the same.

### 13.3 Build time of base B (2026-11-23)

Base B (one solution, 123 projects, 97 X# compiles, Release|x86, `/t:Rebuild /m`), four runs alternating ANTLR / new parser, NuGet
warm, compiler server and MSBuild nodes fresh per run; compiler time is the sum of the compiler's own "Compilation time" lines (the
compiles run in parallel, so the sum is larger than the wall time).

| | Run 1 | Run 2 | Mean | Change |
|---|---:|---:|---:|---:|
| Wall time, ANTLR | 922 s | 1,038 s | 980 s | |
| Wall time, new parser | 719 s | 756 s | 738 s | **−25 %** |
| Compiler time, ANTLR | 4,264 s | 3,493 s | 3,878 s | |
| Compiler time, new parser | 1,962 s | 2,273 s | 2,117 s | **−45 %** |
| Longest single compile, ANTLR / new parser | 376 / 170 s | 275 / 163 s | | **−45 %** |

No errors in any run. The machine was noticeably slower than in the morning runs of §13.2 (new parser 289 s then, 719–756 s now),
so only the alternating pairs are compared. On this VO base, whose compiles are parse-heavy, the gain is far above the study's
estimate for the repo (3–10 % per project, §5.1): ANTLR's parse, including its LL fallbacks, is a large share of the compile there.


# The New X# Parser in the Compiler: Results and the Decisions We Ask For

| | |
|---|---|
| **For** | the X# developers |
| **Date** | 2026-11-25 |
| **Status** | all work below is on local branches, nothing is merged or pushed; nothing changes for users without an explicit opt-in |
| **Details** | `2026-11-22-compiler-front-end-study.md` (study, sections 11 and 13), `2026-11-22-compiler-bridge-prototype-report.md` (bridge), `2026-11-24-xnode-facts-design.md` (step 4a), `../open-items.md` (OI-nnn) |

## 1. In one paragraph

The Roslyn-style parser written for the Visual Studio integration (`XSharp.Syntax`, on the IDE branch) can also parse for the
compiler. A bridge converts its tree into exactly the ANTLR context objects the existing error analysis and tree transformations
consume, so everything after the parser stays as it is. Behind an opt-in switch the compiler produces **the same output** as today
(byte-identical `XSharp.Core`, identical IL for the whole runtime and two large commercial VO code bases, identical compiler test
suite) and builds **25–35 % faster** on large VO code (parse step about 2x faster; on .NET 9 the `XSharp.Core` compile is 60 %
faster). The default stays ANTLR, and any file the new parser does not take falls back to ANTLR automatically. We ask for a go to
merge it behind the switch after the IDE branch, and for three direction decisions (section 7).

## 2. What exists

- **The new parser** (`XSharp.Syntax`): hand-written recursive descent, lossless tree with error recovery, all dialects (Core, VO,
  Vulcan, Harbour, XBase++, FoxPro). In the IDE it already replaces the old parser for colorization, the code model, Find All
  References and inlay hints (IDE branch `feature/parser-phase1-diff`).
- **The compiler bridge** (`XSharpCodeAnalysis/XSharpSyntax/Bridge`): reads the compiler's own preprocessed tokens (UDC,
  `#include`, `#ifdef` unchanged), parses them with the new parser and builds the ANTLR contexts of `XSharpParser` from its tree.
- **The switch**: `/parser:antlr|xs|xs-verify`, the environment variable `XSHARP_PARSER`, or the MSBuild property `XSharpParser`.
  Default `antlr`, under which no new code runs. `xs` falls back to ANTLR per file on any diagnostic of the new parser, a token
  mismatch, a construct the bridge cannot build, or an exception, so syntax errors keep ANTLR's messages. `xs-verify` parses with
  both and reports any difference in the trees.
- **Step 4a** (done on top): the binder, lowering, symbol and Roslyn code no longer casts `XNode` to ANTLR context types; it asks
  named facts (`IXNodeFacts`). Output byte-identical. This prepares the later removal of the contexts and needs no decision now.

## 3. Correctness evidence

| Check | Result |
|---|---|
| Tree equality (every context class, child, token, `Start`/`Stop`, parent and labeled field compared) | every unit identical on the repo corpus (73,128 units), the IDE fixtures (553) and two commercial VO code bases (81,488 and 671,060 units); three fixture units allowlisted where ANTLR's reading turns sensible code into a compile error (OI-284, section 7) |
| Compiler test suite, all three modes | identical results; `xs-verify` reports no difference and no fallback |
| `XSharp.Core`, `/deterministic` | byte-identical DLL and PDB with ANTLR and with the new parser |
| Whole runtime (`Runtime.slnx`) | the same 98 diagnostics; identical IL in all assemblies (the solution build itself is not reproducible run to run, OI-286, so the comparison is by IL) |
| Two commercial VO code bases, compiled whole (31 and 97 compiles) | the same diagnostics, identical IL in all assemblies (one assembly varies between two ANTLR runs too: a `[CallerLineNumber]` bug, since fixed in PR #2194) |
| Self test of the comparison | finds 100 % of 12,381 planted tree mutations |

## 4. Speed

| Measurement | ANTLR | New parser + bridge |
|---|---:|---:|
| Parse step, single thread (repo / VO code base) | 1 | 0.50 / 0.54 (about 2x faster) |
| `XSharp.Core`, cold `xsc` (net472) | 4.18 s | 3.57 s (−15 %) |
| `XSharp.Core`, compiler server | 0.80 s | 0.69 s (−14 %) |
| `XSharp.Core`, `xsc` on .NET 9 | 4.0 s | 1.6 s (−60 %); ANTLR's parse allocates 3.3 GB for 71 files there, the new parser 72 MB |
| Whole runtime, rebuild (one run each) | 117 s | 74 s |
| VO code base A (31 compiles), rebuild, best of three alternating runs | 84.5 s | 54.9 s (−35 %) |
| VO code base B (123 projects, 97 compiles), rebuild, alternating pairs | 980 s wall, 3,878 s compiler time | 738 s (−25 %), 2,117 s (−45 %) |

On VO code base A the ANTLR parse was 87 % of the compiler front end's CPU time; with the new parser the front end shrinks from
230 s to 43.5 s (summed over all files). The bridge itself costs 17 % of that remaining front end: a later lowering straight from
the new tree (section 6) would add only 2–4 % of build time, so the speed is available now and does not wait for further work.

## 5. Costs and risks

| Risk | Mitigation |
|---|---|
| A grammar change touches three places until the transformation reads the new tree: `XSharp.g4`, the new parser, the bridge | the tree-equality gate and `xs-verify` fail on drift; the bridge is mechanical (one builder per rule) |
| A difference the corpora do not contain | default stays `antlr`; per-file fallback; `xs-verify` in CI and for users who want to check their code |
| Syntax-error messages | unchanged: a file with a syntax error is parsed by ANTLR as today |
| Memory: the bridge allocates about three times the new parser's tree | matters for an IDE or language-server host more than for a build; goes away with the later lowering |
| Merge order | the IDE branch first (its prerequisites OI-014, OI-216, OI-251); the bridge is based on it |

## 6. Where this can lead (no decision needed now)

- **Removing ANTLR from the compiler**: the transformation would read the new tree construct by construct, each step byte-identical
  against the `antlr` switch. Two calibrations (control statements; VO binary and assignment expressions, the hard end) converted
  in under an hour each, byte-identical, and with step 4a no downstream code broke. Estimate: weeks of focused work, not
  person-years; the remaining hard parts are the aliased/macro/memvar forms, codeblocks and the FoxPro and XBase++ dialects.
  Needs the syntax-error decision of section 7.
- **Compiler semantics in the editor**: with the compiler on the new parser the binder's view can reach the editor per token:
  exact references and rename, binder types for Quick Info, live compiler diagnostics, and later the base of a language server
  (VS Code, Rider). Semantics on half-written code needs the same syntax-error decision and a member-wise lowering.

## 7. Decisions we ask for

1. **Go to merge the bridge behind the switch**, after the IDE branch: default `antlr`, opt-in through `XSharpParser=xs` /
   `/parser:xs`, compiler tests in CI in both modes. A release later, when field reports are clean, make `xs` the default.
2. **The syntax-error policy**: may the compiler report the new parser's syntax errors (its own XS1003/XS1073/XS9002 messages)
   instead of falling back to ANTLR for such files? Today's answer is "no" (fallback). A "yes" is the precondition for removing
   ANTLR and for semantics on half-written code in the editor; it changes user-visible error texts.
3. **Direction**: do you want ANTLR removed from the compiler in the long run, and do you want compiler semantics in the editor?
   Either answer keeps step 1 useful; they decide whether the follow-up work of section 6 is worth starting.
4. **Three ANTLR readings** that turn sensible code into compile errors (`await := await + 1` in an ASYNC method,
   `? stackalloc + 1` with a local of that name, `FROM c IN (list) WHERE (c:Id == 1)`): the new parser reads them as the user
   meant. Should ANTLR be fixed to match (an issue is prepared, OI-284), or should the new parser imitate ANTLR?

## 8. Smaller items for your attention

- **.NET Core compiler output is not deterministic** (OI-298): the static functions class name uses `string.GetHashCode()`
  (`XSharpTreeTransformationCore.cs`), randomized per process on .NET Core; independent of the parser.
- **The runtime solution build is not reproducible** between two runs (OI-286); single projects are.
- **`CompilationUnitSyntax.XSource`** is public and returns an ANTLR context; no caller in the repo (OI-296).

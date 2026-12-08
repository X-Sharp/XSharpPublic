# Phase 1, IDE Integration: the Incremental IDE Adapter (OI-125)

| | |
|---|---|
| **Status** | Approved (user, 2026-10-28) |
| **Date** | 2026-10-28 |
| **Parent spec** | `2026-10-26-parser-phase1-ide-integration-design.md` (increment 1; §6.2 criterion 2, §8 out of scope, §9 risks) |
| **Basis** | Gate 1 report `2026-10-27-parser-phase1-ide-integration-report.md` §3; the adapter probe of 2026-10-28 (§2.2) |
| **Open items taken** | OI-125 (this spec), OI-131 (new path), OI-132 (measurement), OI-133 (preparation), OI-135 (closed), OI-110 (the option-off ETW run) |
| **Open items created** | OI-138 (criterion 2 (b) after the adapter), OI-139 (double `ParseAsync` on the old path) |
| **Branch** | local `feature/parser-phase1-diff` (head `e352ed4a95`, rebased on `origin/dev` `7da6a8b4d3`, not pushed) |
| **Kind** | One step, one implementation plan, two stages (A always, B behind a measured threshold) |

## 1. Goal

Make `XsIdeAdapter` cheap enough that Gate 1 criterion 2 (c) passes in VS 2022, and make the cold side (the walker's full
build) as cheap as the adapter can make it. Then measure criterion 2 again in VS, and record what is still missing for
criterion 2 (b).

Today (Gate 1 report §3):

| Criterion | Measured | Bar | Adapter share |
|---|---|---|---|
| 2 (c) whole step p95 | 115.0 ms | 101.9 ms (old step) | adapter p95 65.1 ms of the step |
| 2 (b) cold walk sum | 21.2 s | 11.0 s (lex + XsParser) | adapter 9.7 s, parse 10.45 s, converter 1.1 s |

### 1.1 Decisions (user, 2026-10-28)

| ID | Question | Decision |
|---|---|---|
| D1 | Criterion 2 (b) cannot pass through the adapter alone: parse (10.45 s) plus converter (1.11 s) is 11.56 s, above the 11.0 s bar before any adapter time; the median leaves the adapter 0.16 ms against 0.50 ms today. What does this spec do about (b)? | **Adapter and measurement.** The adapter gets cheap on both sides; 2 (c) is shown. For 2 (b) the remaining gap is measured; parse and converter speed go to a new item (OI-138) with the numbers. |
| D2 | OI-131 and OI-132 are targeted "with OI-125". | **Fix OI-131, measure OI-132.** OI-131 is a small task on the new path (§3.4). OI-132 gets an apply breakdown in the cold-walk run that is needed anyway; it is fixed here only if the cause lies in the adapter's output, otherwise it stays open. |
| D3 | How is 2 (c) shown? | **Bench gate plus a VS run.** A bench target for the adapter (net48) decides during the work; then a VS run as in the Gate 1 report (replay and cold walk, option on and off). OI-133 (Release build) is a preparation task. |
| D4 | Which approach? (§3, alternatives in §3.5) | **Stage A, then stage B behind a threshold.** A: one scan per tree instead of seven walks. B: reuse per member by green-node identity, built only if the bench adapter p95 (net48, concat-vo) is above 10 ms after A; otherwise B becomes an open item with the measured values. |

Ruling of the same session: **OI-135 is closed.** The experimental hive `17.0_1333e1baExp` is available to this session
alone again (user, 2026-10-28), so no hive of its own (`/rootsuffix`) is needed. The AutoRecover part was already fixed in
`vsrun.ps1`; the manual check of the deployed assemblies becomes a scripted step of the measurement (§6.3).

## 2. Current state (2026-10-28)

### 2.1 What the adapter does per update

`XsIdeDocument.Reparse` calls `XsIdeAdapter.Build(tree, options)` and, with `Comments`, `CommentsOf(tree)` on every
update. On the new tree that means:

| Part | Walks of the whole tree |
|---|---|
| `PseudoEntityBuilder.Build` | `DescendantTrivia` (preprocessor lines, skipped tokens; each lexed with `SourceLexer`); `DescendantNodes` pruned at statement blocks (skipped entities, global attributes) |
| `EntityBuilder` constructor | `DescendantTrivia().Any(DocCommentTrivia)` for `_hasXmlDoc` |
| `EntityBuilder.Visit` | the member lists only, recursively into containers |
| `BlockBuilder.Build` (`Blocks` on) | the structural node walk; `DescendantTrivia` for the preprocessor blocks (each line lexed again) |
| `XsIdeAdapter.Unsupported` | `GetParseDiagnostics`; `DescendantNodes` for the opaque UDC statements |
| `XsIdeDocument.CommentsOf` (`Comments` on) | `DescendantTrivia`; preprocessor lines, skipped tokens and disabled text lexed again |
| `LocalBuilder.Build` (`Locals` on) | per member body; not on the editor or walker path |

Four whole-tree trivia walks and up to three node walks per update. Every update has a new tree, so the red nodes are
created again by the first walk.

`_hasXmlDoc` is only a shortcut: without doc comment trivia, `XmlComments` returns null anyway. The walk can go without a
replacement.

Statement blocks are closed within a member (BlockBuilder recurses through the statement nodes). Only the preprocessor blocks
(#region, #ifdef, ...) pair directives across members.

Callers:
- **Editor** (`XSharpClassifier.ParseWithNewParserAsync` → `SourceWalker.NewDocument(text, TRUE, FALSE)`): Blocks on,
  Locals off, Comments on; one `XsIdeDocument` per buffer, `Update` per version.
- **Walker** (`SourceWalker.ParseText(cSource, FALSE, FALSE)`): Blocks off, Locals off, Comments on; a full parse, the
  document is dropped.
- **`ParseLocals`**: a full parse of the wrapped member text with Locals on.

### 2.2 The adapter probe (2026-10-28)

A throwaway harness (outside the repo) took `XsIdeDocument` apart by reflection and timed each part on the tree after
each update.
- **Build:** net9.0 Release DLLs of `Artifacts/bin/XSharpSyntax.Diff/Release/net9.0`, built 2026-10-27 07:34, i.e. before
  the final-review fixes. Those fixes touch the locals only, which are off here.
- **Edits:** the first 1,000 inserts of the VS replay's `keystroke-edits-5000.tsv` on `concat-vo.prg` (10,185 lines), each
  followed by its undo. The first 100 were warm-up, so 900 timed inserts.
- **Setup:** pinned to the P-cores; editor options (VO, Blocks on, Locals off, Comments on).

Per timed insert, ms:

| Part | p50 | p95 | warm second run, p50 |
|---|---:|---:|---:|
| reparse (`WithChangedText`) | 0.13 | 0.51 | |
| `PseudoEntityBuilder` (first walker: creates the red nodes) | 4.14 | 20.90 | 2.76 |
| `EntityBuilder` | 4.47 | 14.94 | 4.16 |
| `BlockBuilder` | 4.59 | 9.48 | 4.54 |
| `Unsupported` | 1.41 | 1.95 | 1.38 |
| `CommentsOf` | 2.74 | 4.41 | 2.74 |
| **adapter total** | **20.67** | **38.70** | |
| reference: one `DescendantTrivia` walk / one `DescendantNodes` walk / `GetParseDiagnostics` | 2.92 / 1.38 / 0.00 | | |

The run allocated about 14.7 GB over 1,000 insert-undo pairs. Each insert had two adapter builds plus the two reference
walks, so that is roughly 6–7 MB per build.

Full parses of the same file (walker options: Blocks off), median of 30 runs after 10 warm-up runs:
- parse 52.65 ms;
- pseudo 4.68, entity 5.49, unsupported 1.71, comments 3.20 ms;
- **walker adapter 16.82 ms (32% of the parse).**

Readings:
- Two thirds of the adapter time are the repeated walks, not the entity logic.
- On concat-vo the walker adapter costs a third of the parse. In the VS cold walk over external base A it cost 93% (9.7 s
  against 10.45 s). The difference is not explained: the files are small, the walk runs on several threads, and the GC
  setting differs. `facadewalk` (§6.2) measures it per file.
- The probe ran on net9; VS runs net48. For orientation: the bench's net48 adapter p95 on concat-vo (67.3 ms, increment 1
  Task 4) was close to VS's (65.1 ms), so the net48 bench is the right gate for VS.

## 3. Architecture

```
XsIdeDocument.Update ──► WithChangedText ──► XsIdeAdapter.Build(tree, options, cache?)
                                                │
                       stage A: TreeScan.Of(tree)  (one trivia pass, PP lines lexed once)
                                                │
                       stage B: MemberFragments (green node + context) ── reuse or build per member
                                                │
                       file-level passes (USING / following-entity / end-of-file rules, Merge,
                       preprocessor block pairing, ordering) ──► IdeFile + comments
```

### 3.1 Stage A: one scan per tree

A new internal class `TreeScan` in `XSharp.Syntax.Ide` is built once per tree by `XsIdeAdapter.Build` and passed to the
builders:
- **One trivia pass** over `tree.Root.DescendantTrivia()` (or a cheaper token-level scan, §3.1.1). It collects, in document
  order:
  - the preprocessor line trivia, each with its `SourceLexer` tokens, lexed once;
  - the skipped-tokens trivia, with its tokens when a consumer needs them (attribute lines, comments);
  - the disabled-text trivia, with its tokens for the comments;
  - the comment trivia (single-line, multi-line).
- **No doc-comment flag.** `EntityBuilder._hasXmlDoc` and its walk are removed; `XmlComments` reads the first token's
  leading trivia as today, and its result is the same without the shortcut.
- **The opaque UDC statements** are collected by the walk that already visits them: `BlockBuilder.Visit` when Blocks is on,
  otherwise the member walk of `PseudoEntityBuilder` extended to the statement level only when `Unsupported` is on (§3.2).
  `Unsupported` takes the list instead of its own `DescendantNodes` walk.

The builders read the scan instead of walking the tree for trivia:
- `PseudoEntityBuilder.Build(tree, scan)`;
- `EntityBuilder.Build(tree, pseudoEntities)` without `_hasXmlDoc`;
- `BlockBuilder.Build(tree, scan)` (`AddPreprocessorBlocks` from the scan's preprocessor lines);
- `XsIdeAdapter.Unsupported(tree, statements)`;
- `XsIdeDocument.CommentsOf(tree, scan)`.

Their logic and their output order stay unchanged.

**Output contract:** the `IdeFile`, the include files and the comments are byte-identical to today's for every input
(§6.1).

#### 3.1.1 Trivia pass, fallback step

If the plan's measurement after A shows the single `DescendantTrivia` pass as the largest remaining part, the documented
fallback is a token scan: walk `DescendantTokens`, and read only the trivia lists of tokens whose leading or trailing
trivia contains a kind other than whitespace and end of line. This is an implementation choice inside `TreeScan`, with
the same output.

### 3.2 Option `IdeParseOptions.Unsupported`

- New property, default `true`, so the diff runner, the seam check and the tests see no change.
- With `false`, `IdeFile.Unsupported` stays empty, and neither the diagnostics nor the UDC statements are collected.
- `SourceWalker.NewDocument` sets it to `XSettings.EnableParseLog`: the code model reads `Unsupported` only to log the
  count (`ParseDocument`).
- With Blocks off as well (the walker), no node walk below the member level remains.

### 3.3 Stage B: member fragments (only if the threshold of §6.2 is crossed)

**Basis in the parser.** `XsIncrementalParser` re-parses one top-level entity or one container member per update (two
when the first line of an entity changed, `IncrementalRange` / `IncrementalMemberRange`) and reuses the green nodes of
everything else. It reparses incrementally only when the entity starts at the beginning of a line, right after an EOS with
a line break (`NotAtLineStart` otherwise). So a reused member starts at column 0 in the old and in the new text.

**Fragment.** For every member node that `EntityBuilder.Visit` visits (top-level members and members of containers at any
depth), the adapter keeps a `MemberFragment` with everything the member adds to the model:
- its entities, including local functions;
- its statement blocks (Blocks on);
- the comments, pseudo-entities and preprocessor directives (lexed) of its trivia;
- its unsupported regions (`node.GetDiagnostics()` and its opaque UDC statements; Unsupported on);
- the state `EntityBuilder` collects today across the file: its entries in `_endLineEntities`, `_skippedEntityStarts`,
  `_usings`, `_declarationStarts`, `_localEntities`, and whether it is a `_lastFunction` candidate;
- the member's full-span start offset and start line at build time.

A container (namespace, class, structure, interface, enum, VO struct) has a fragment for its own header and END line; its
members have fragments of their own. The EOF token's leading trivia has a small fragment that is always rebuilt.

**Key.** The member's green node (`node.Green`; `XSharp.CodeAnalysis` already grants `XSharp.Syntax.Ide` its internals)
together with the context `Visit` passes in from outside:
- the parent path;
- the namespace stack;
- the type full-name stack;
- `beforeEndLine` (depends on the next sibling);
- `closedByEndLine` of a container.

The context is joined into one string. The same green node with a different context is built again.

**Update.**
1. Walk the member lists of the new tree. Descend only into containers whose green node is new.
2. For each member take the fragment of the previous update, or build it (in practice one or two members).
3. **Materialize copies** of the fragment's Ide objects, shifted by Δoffset (new start − old start) and Δline (new start
   line − old start line); columns stay. Copies, because the file-level passes change spans in place (end-of-file rule,
   `Merge`, the USING and following-entity rules) and the fragments must stay untouched.
4. Run the file-level passes on the joined lists, unchanged from stage A:
   - `ApplyUsingEndRule`, `ApplyFollowingEntityRule`, `ApplyEndOfFileRule`, `Merge`;
   - the pairing of the preprocessor blocks from the directives of all fragments;
   - the ordering of blocks and unsupported regions;
   - the de-duplication of attribute-line starts (`PseudoEntityBuilder._attributeStarts`) across fragments.

   Rules that look at the tree (`ApplyUsingEndRule`: `FindToken`, `GetPreviousToken`) look at the new tree.
5. Replace the cache with the fragments of the new tree's green nodes; the rest are dropped.

**Every position field is shifted.** The shift routine covers each position in the model:
- `IdeSpan` (lines, columns, Start, Stop) of entities and parameters;
- `IdeToken` (Start, Line) in BlockTokens, blocks and block children;
- `IdeEntity.StartOfXmlComments`;
- `IdeUnsupported` Start/Stop;
- `IdeComment.Line`.

A test enumerates the model's properties by reflection, so a new position field cannot be missed (§7).

**Not used for:**
- `Locals = true`: the `ParseLocals` path parses a small wrapper text in full anyway.
- `XsIdeDocument.Parse`, and a full reparse inside `Update`: the cache starts empty, and the result is stage A's.
- The walker: it has no document and so no cache.

**Expected:** O(members) to walk and copy (about 800 fragments on concat-vo) plus one member build: an estimated 1–2 ms
per keystroke, independent of the file size. This is an estimate; the plan measures it.

**Memory:** one fragment set per open buffer, of the order of its `IdeFile`.

### 3.4 Editor path: OI-131 on the new path

- `IdeDocumentState` records, under `_ideGate`, the snapshot whose result it has already handed to a caller.
- A second `ParseAsync` for the same snapshot (`LexAsync` and `Parse()` both start one) gets a new outcome,
  `AlreadyCurrent`. It skips convert, apply, the region tags and the repaint, and still raises `ParseCompleted`, which the
  replay waits for.
- The hand-over is recorded under the gate, not after the apply, so a caller that waited while the first one applies skips
  too.
- If the first caller falls back to XsParser, the model still counts as current for that version.
- The old path is unchanged: with the option off, the behaviour stays as it is (the old path's double parse is OI-139).

### 3.5 Alternatives not taken

- **Stage B without stage A:** the cold side (walker, criterion 2 (b)) gets nothing from reuse; A is the only lever
  there, and B builds on its scan.
- **Shifting the previous `IdeFile` by the text change ranges** and rebuilding only the changed region: what the
  incremental parser really rebuilt (crumbling, preprocessor fallbacks) shows in green-node identity, not in text
  positions. Rejected as fragile.

## 4. Data flow per consumer

| Consumer | Today | Stage A | Stage B (if built) |
|---|---|---|---|
| Editor (`Update`) | full adapter build per version | one scan per version; Unsupported only with the parse log | members reused by green node; file-level passes per version |
| Walker (full parse) | full adapter build, Blocks off | one scan, no node walk below the members | unchanged from A |
| `ParseLocals` | full build with Locals | one scan | unchanged from A |
| Diff runner, seam, tests | full build | one scan, Unsupported on (default) | unchanged from A |

## 5. Error handling and concurrency

### 5.1 Error handling

- **Stage A:** as today. An exception in `Build` gives `IdeFile.Crash`, and the code model falls back to XsParser.
- **Stage B:** an exception while reusing or joining fragments is not a crash. `Update` builds the same tree in full with
  stage A in the same call and drops the cache. The count goes into `IdeUpdateStats.ReuseFallbacks`, logged when the parse
  log is on. If the full build throws too, the existing crash path applies.
- **New stats fields:** `IdeUpdateStats` gets `FragmentsReused` and `FragmentsBuilt` (stage B only). The VS log line and
  `--analyze-vs-log` read them as optional fields, so older logs stay readable.
- **Debug check:** `IdeParseOptions.VerifyReuse` (stage B, default off) builds each incremental result in full as well and
  throws on a difference. It is for tests; the bench and the replay leave it off.

### 5.2 Concurrency

- `TreeScan` belongs to one tree and has no static state.
- The fragment cache is instance state of `XsIdeDocument`. The instance is not thread-safe anyway, and the editor
  serializes it through `_ideGate`.
- The walker keeps no cache, so its parallelism is unchanged.

## 6. Verification

### 6.1 Correctness

- **Stage A, byte identity:**
  - the gate run of `XSharpSyntax.Diff` (`baseline.tsv` unchanged, in-scope U 0, oracle as before);
  - the golden tests;
  - the seam check (`XsParserBaseline seam`): condition (a) on the repo corpus.
- **Stage B:**
  - the existing random-edit test (`Update` equals a fresh `Parse`, JSON) passes;
  - plus targeted edits (§7);
  - plus a run of the 5,000-edit chain on concat-vo with `VerifyReuse` on.

### 6.2 Bench gate (net48, during the work)

- **Keystroke:** the existing `XsParserBaseline facadekeystroke` (concat-vo, insert-undo chain, seed 4711) records
  `AdapterMs` per timed insert. It is run before A as a reference and after A.
- **Threshold (D4):** adapter p95 above **10 ms** after A → stage B is built and measured with the same run. Otherwise
  stage B becomes an open item with the measured values.
- **Cold, new bench child `facadewalk <folder>`:** for every `.prg` of a folder, it times a full `XsIdeDocument.Parse` with
  the walker's options (Blocks off, Locals off, Comments on, Unsupported off), split into parse and adapter (`Stats`). It
  runs on one thread, pinned to the P-cores, and writes sums, medians and p95.
- **`facadewalk` runs over:**
  - the repo corpus;
  - a local copy of external base A, out of the repo: only numbers are recorded, no file names, no code.

  These runs are a preview of 2 (b) without VS and a number for OI-138. They also explain the gap between concat-vo (32%)
  and the VS cold walk (93%), §2.2.

### 6.3 VS run (at the end, experimental hive `17.0_1333e1baExp`)

1. **Release build (OI-133):** build the compiler in Release (`buildcompiler.cmd Release`) and deploy a real Release VSIX.
   If that fails, the Release mix of 2026-10-27 (report §3.1) is documented as the procedure, and OI-133 stays open.
2. **Check before every run** (replaces the manual check of OI-135): `vsrun.ps1` (outside the repo) compares path, file
   version and time stamp of the deployed `XSharp.Syntax.Ide.dll`, `XSharp.CodeAnalysis.dll` and `XSharp.CodeModel.dll`
   with the build output, and stops on a difference.
3. **Replay ON and replay OFF** as in the Gate 1 report §3.2 (5,000 timed insert-undo pairs, 100 warm-up, seed 4711,
   `devenv` pinned and opted out of EcoQoS). Both are recorded with ETW (`Microsoft-Windows-DotNETRuntime`, GC keyword,
   `logman` / `tracerpt`), which supplies the option-off ETW run of OI-110. OFF is measured again, not taken from
   2026-10-27, because the build and the base changed since.
4. **Cold walk ON and OFF** over external base A, with the rewalk forced by the database marker. The walker's log line also
   splits apply into `SetTypes`, `SaveToDatabase` and `NotifyClients` (OI-132).
5. **Analysis:** `--analyze-vs-log` as before, plus the stage B fields when present.

### 6.4 Report

`specs/<date>-parser-phase1-incremental-adapter-report.md` with:
- the bench numbers before A, after A, and after B if B was built, and the threshold decision;
- the `facadewalk` numbers;
- the new verdicts for criterion 2 (a), (b), (c), with the same machine-state record as the Gate 1 report;
- the 2 (b) gap in numbers (into OI-138);
- the apply breakdown (into OI-132);
- the ETW comparison ON/OFF (into OI-110);
- the fallback, reuse-fallback and Unsupported counts.

## 7. Tests

- **`XSharpSyntax.Tests`, stage A:**
  - `Unsupported = false` gives the same `IdeFile` except an empty `Unsupported` list (repo corpus sample, VO and Core).
  - A file with doc comments and one without give the same `XmlComments` as before (golden fixtures cover both).
  - A file with #region, #ifdef and #include lines: preprocessor blocks, pseudo-entities and comments unchanged (golden).
- **`XSharpSyntax.Tests`, stage B (if built):**
  - Random-edit test extended with targeted edits:
    - at member boundaries;
    - in END lines of members and types;
    - in USING lines;
    - in attribute lines (`[A];` and standalone);
    - in doc comments above a member;
    - around #region / #endregion;
    - in the last entity of the file (end-of-file rule);
    - inside a Core class (container member) and in a VO-style top-level method.
  - `VerifyReuse` throws on a planted difference (test hook).
  - A full reparse inside `Update` empties the cache (`FragmentsReused` 0 for that update).
  - The shift routine covers every position property of `IdeModel` (reflection over the model types).
- **VS side (OI-131):** no unit test, as with the final-review VS fixes. Verification: a hand-typed session with the parse
  log shows one convert/apply per version, and the replay smoke (50 edits) has 0 missing and 0 timeouts.
- **Existing:** the full `XSharpSyntax` suite and the gate run stay green; VS 2022 builds, and VS 2019 still compiles.

## 8. Scope

**In scope:**
- `TreeScan` and the builders reading it;
- `IdeParseOptions.Unsupported` and its VS setting;
- stage B behind the threshold, with `VerifyReuse` and the stats fields;
- OI-131 on the new path;
- `facadewalk`;
- the VS run preparation (OI-133, the assembly check);
- the VS runs ON/OFF with ETW and the apply breakdown;
- the report and the open items.

**Out of scope:**
- the converter's and the parser's speed in the walker → OI-138;
- OI-131 on the old path → OI-139;
- a fix for OI-132 unless its cause lies in the adapter's output;
- the full reparses inside the insert-undo chain (OI-134);
- colorization (OI-124);
- reuse of locals.

**Size:** stage A about one week; stage B one to two weeks if built; the VS run and the report about two days.

## 9. Risks

| Risk | Counter-measure |
|---|---|
| Stage A changes the output unnoticed | Gate run, goldens and seam (a) compare byte for byte (§6.1) |
| Stage B misses a rule that crosses member boundaries | Context key (§3.3), targeted random edits, `VerifyReuse` over the 5,000-edit chain |
| A new position field in `IdeModel` is not shifted | Reflection test over the model types (§7) |
| The bench threshold does not reflect VS | Bench and VS adapter p95 were close in increment 1 (67.3 vs 65.1 ms); the VS run checks it |
| The 93% adapter share of the VS cold walk has a cause outside the walks (threads, GC) | `facadewalk` per file on base A before the VS run (§6.2); findings go into the report |
| A Release VSIX still does not build (OI-133) | The 2026-10-27 Release mix as the documented procedure |

## 10. Open items

- **OI-125:** this spec; decisions D1–D4.
- **OI-131:** target this spec, new path only (§3.4).
- **OI-132:** measured in §6.3 step 4; fixed here only if the adapter's output is the cause.
- **OI-133:** preparation step §6.3 step 1.
- **OI-135:** closed (§1.1 ruling).
- **OI-110:** the option-off ETW run is part of §6.3 step 3.
- **New, OI-138:** criterion 2 (b) after the adapter. Parse (10.45 s) and converter (1.11 s) in the walker are already
  above lex + XsParser (11.0 s) without any adapter time. The report of this step fills in the new numbers.
- **New, OI-139:** the double `ParseAsync` per version on the old path (OI-131's cause with the option off); before the
  default switch.
- **If stage B is not built:** the report adds an item "stage B (member fragments)" with the measured values.

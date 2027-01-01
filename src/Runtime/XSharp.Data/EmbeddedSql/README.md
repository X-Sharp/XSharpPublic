# Getting Started with Embedded SQL Architecture

X# runs embedded SQL against tables and cursors in the current data session. This guide follows one SELECT from the command text to the result cursor. Along the way, you’ll see why the engine separates finding possible matches, checking rows and producing output.

[Trace a SELECT](#follow-a-select-through-the-source) · [Find the right folder](#find-the-owner-of-a-decision) · [Open the detailed architecture guide](Architecture.md)

## Start with one query

```sql
SELECT COUNT(*) FROM broad_rows
    WHERE Extra = 0 AND Id > 10
    INTO CURSOR broad_out
```

The WHERE condition is a **predicate**. A row qualifies when the predicate is true. This query comes from [`CompoundPredicateTests.IntersectRanges`](../../XSharp.EmbeddedSQL.Tests/CompoundPredicateTests.prg). Its [test fixture](../../XSharp.EmbeddedSQL.Tests/BroadRangeTests.prg) creates 1,024 rows with IDs from 1 through 1,024. The `byid` index orders records by `Id`. The unindexed `Extra` field holds the remainder of `Id` divided by two.

| Question | Answer with the index in use |
| --- | --- |
| Which records might match? | The index identifies 1,014 records with `Id > 10`. These are the **candidates**. |
| Which actually match? | The scan still checks `Extra = 0`. This remaining condition is the **residual predicate**. The 507 even IDs pass. |
| What does the caller receive? | `broad_out` contains one row holding the count **507**. The FoxPro variable `_TALLY` is **1** because SELECT returned one row. |

The index proves only part of the predicate. Counting the index entries directly would give the wrong answer. With optimization disabled, the engine can check the entire predicate on each row and produce the same result.

## How SQL reaches the data

A **work area** holds an open table or cursor, along with state such as the current record and active index order. An **alias** names a work area. In the example, `broad_rows` names the source and `broad_out` names the result **cursor**, a temporary table the caller can browse like other tables.

A **replaceable database driver (RDD)** performs operations such as positioning a record, reading a field and seeking an index key. This matters when debugging SQL because moving a record pointer can change what a later field read returns.

```mermaid
flowchart TD
    Fox["FoxPro commands<br/>XSharp.VFP"] --> Engine["SqlEngine · XSharp.Data"]
    Shared["Shared commands<br/>XSharp.Data"] --> Engine
    Engine --> Dispatch["Parse SQL and dispatch"]
    Dispatch --> Read["SELECT"]
    Dispatch --> Write["INSERT, UPDATE, DELETE"]
    Dispatch --> Schema["CREATE, ALTER, DROP"]
    Index["Query optimizer"] -.-> Read
    Index -.-> Write
    Read --> Results["Results"]
    Results --> Storage["Cursor and table storage"]
    Schema --> Storage
    Read --> Areas["Work areas and RDDs"]
    Write --> Areas
    Storage --> Areas
    Areas --> Drivers["Drivers · XSharp.Rdd"]

    classDef host fill:#E8EEFF,stroke:#6179AD,color:#1E335E
    classDef sql fill:#E3F5EF,stroke:#458673,color:#153F36
    classDef optimizer fill:#FFF1D6,stroke:#B47B26,color:#603C09
    classDef database fill:#EDF0F4,stroke:#78879C,color:#243449
    class Fox,Shared host
    class Engine,Dispatch,Read,Write,Schema,Results sql
    class Index optimizer
    class Areas,Drivers,Storage database
```

Visual FoxPro (VFP) compatibility includes what happens to the active work area and `_TALLY` as well as which rows come back. The [FoxPro wrapper](../../XSharp.VFP/SQL/EmbeddedSql.prg) and [shared wrapper](EmbeddedSql.prg) supply dialect-specific behavior such as array output. Both route SELECT to [`SqlEngine.SelectDestination`](Results/Destinations.prg) in XSharp.Data. The diagram follows SQL text. A caller can also [execute a previously parsed SELECT](../../XSharp.VFP/SQL/EmbeddedSql.Compatibility.prg).

The [SQL parser](../Parser/Sql/) and [query optimizer](../Query/) sit alongside `EmbeddedSql` in XSharp.Data. The parser describes the statement. The optimizer analyzes indexable conditions for multiple kinds of statements. Dotted arrows show where those decisions can help. [XSharp.Core](../../XSharp.Core/) and [XSharp.RT](../../XSharp.RT/) supply session and driver contracts implemented by [XSharp.Rdd](../../XSharp.Rdd/).

## Follow a SELECT through the source

An **execution plan** records how the engine will carry out a statement. For example, the same parsed WHERE clause can lead to an index lookup or a full scan. Start with the ordinary cursor path below. The dotted paths show two ways that execution can change.

```mermaid
flowchart TD
    Bind["Open and bind sources"] --> Plan["Plan the query"]
    Plan --> Scan["Check candidate rows"]
    Scan -->|Aggregate input| Groups["Accumulate values"]
    Scan -->|Ordinary rows| Project["Project output values"]
    Groups --> Project
    Plan -.->|Direct aggregate| Project
    Scan -.->|Retry after trial| Plan
    Project --> Collect["Order and limit results"]
    Collect --> Publish["Publish and clean up"]

    classDef plan fill:#FFF1D6,stroke:#B47B26,color:#603C09
    classDef execution fill:#E3F5EF,stroke:#458673,color:#153F36
    classDef output fill:#E8EEFF,stroke:#6179AD,color:#1E335E
    class Bind,Plan plan
    class Scan,Groups execution
    class Project,Collect,Publish output
```

Read these files in order. `SqlEngine` and `SqlSelectExecutionState` are partial classes, so their methods are grouped by responsibility across several files.

1. [Enter the statement](Select/Select.prg). `SqlEngine.ExecuteSelect` acquires statement resources. For a single SELECT branch, `SqlSelectExecutionState.Execute` opens or borrows sources, validates column references and identifies the destination. Each SELECT in a UNION has its own branch.
2. [Prepare the branch](Select/Preparation.prg). Binding connects names to fields and aliases. Compilation turns expressions into operations the engine can evaluate repeatedly. `PrepareSelectInput` brings the WHERE, join, aggregate and access decisions together.
3. [Choose a row source](Select/Access/AccessPlan.prg). A row source supplies the next record or combination of records. The planner pairs it with the conditions still to check. [Predicate coverage](Select/Access/Coverage.prg) determines which checks the index has proved.
4. [Follow the row loop](Select/Execution.prg). `MaterializeSelectRows` asks the [scan](Select/Execution/Scan.prg) for qualifying rows. In the example, the scan checks `Extra`. Without `GROUP BY`, `COUNT(*)` accumulates a single count across all qualifying rows. A query with complete coverage may be able to [read the count directly](Aggregates/DirectAggregates.prg).
5. [Finish the result](Results/ResultCollector.prg). The collector projects output values, handles `DISTINCT` and applies ordering and `TOP` with ties. The [writer](Results/ResultWriter.prg) publishes the result. Simple queries can emit rows as they arrive.
6. [Trace cleanup](Execution/StatementResources.prg). Follow the `FINALLY` block back in `ExecuteSelect`. Statement resources release temporary storage and source scopes even when execution fails.

### What to inspect in the debugger

The caller can reuse parsed syntax. [`SqlSelectExecutionState`](Select/Select.prg) holds the plans and mutable state for **one execution of one branch**. Pause after `PrepareSelectInput` to inspect these decisions.

| Field | What it tells you |
| --- | --- |
| `QueryFacts` | Which expressions may change between evaluations and limit optimization |
| `WherePlan` | The original bound filter and whether subqueries need refreshing |
| `JoinPlan` | How the engine plans to match sources |
| `OrderedPlan` | Which index range or tentative ordered scan is available |
| `AccessPlan` | The chosen row source, residual predicate and reason for fallback |
| `AggregationContext` | How the engine will accumulate groups or read an aggregate directly |
| `SubqueryResults` | Which nested results are available to expressions |
| `OutputPlan` | Which projections, collector and writer produce the result |

For the example, compare `WherePlan:Filter:Predicate` with `AccessPlan:Residual`. The original filter survives even when the current scan can skip a check. That distinction matters if the engine tries another access strategy.

### Why an ordered scan can start over

In [`OrderedAccessTests.TopAndTies`](../../XSharp.EmbeddedSQL.Tests/OrderedAccessTests.prg), a descending `TOP 4` scan finds IDs 1024 and 1023 immediately, then crosses a long gap. The engine can abandon the index walk when it visits too many records for too few matches.

The [ordered trial](Select/Execution/OrderedTrial.prg) keeps those two rows provisional. The index probe restores the source position, the collector discards the provisional rows and the planner chooses a fallback. The retry returns 1024, 1023, 382 and 381 exactly once each. The original predicate belongs to the branch, so it remains available after the scan closes.

## Find the owner of a decision

Each folder groups related decisions and the resources they depend on. Several statements share lookup algorithms, but each statement decides what a match means. For example, a join can return several matching pairs while a joined UPDATE changes each target once.

| Area | Where to look |
| --- | --- |
| Language and semantics | [Parser/Sql](../Parser/Sql/) recognizes syntax. [Expressions](Expressions/) binds and evaluates it. [Values](Values/) defines conversions and comparisons. [Metadata](Metadata/) infers field types, widths and nullability. |
| Statement execution | [Select](Select/), [Dml](Dml/) and [Ddl](Ddl/) coordinate reads, row changes and schema changes. [Execution](Execution/) manages statement resources and nested targets. [Sources](Sources/) opens readers and restores temporary bindings. |
| Optimization and access | [Query](../Query/) finds index candidates. [Optimization](Optimization/) checks strategy eligibility and cost. [Access](Access/) supplies shared lookups. [Select/Access](Select/Access/) chooses the SELECT row source. [Select/Execution](Select/Execution/) walks it and checks rows. |
| Relational operations | [Joins](Joins/) combines sources. [Aggregates](Aggregates/) groups and summarizes rows. [Subqueries](Subqueries/) manages nested results. [Select/Union](Select/Union/) combines branches. |
| Results and storage | [Results](Results/) shapes and publishes output. [Storage](Storage/) manages cursors and table files. [Temporary](Temporary/) holds intermediate data in memory or on disk. [Access/Temporary](Access/Temporary/) builds and probes temporary indexes using that storage. |
| Runtime infrastructure | [Runtime](Runtime/) applies dialect and driver rules and manages work area state. [Diagnostics](Diagnostics/) records strategy choices, work performed and fallbacks. |

## How other operations use the same pieces

- **Joins.** A [join step](Joins/Execution/JoinStep.prg) matches sources using `ON`. In an outer join, rejecting a matched pair in `WHERE` must never cause the join to emit an extra row with NULLs as if no match existed.
- **Subqueries.** A [correlated subquery](Subqueries/Correlation/) reads values from an outer row or group, so the engine must refresh its result when those inputs change unless reuse is safe.
- **INSERT.** The [insert path](Dml/Insert/Insert.prg) resolves the target and maps input values to columns. `INSERT SELECT` first materializes the source so appending rows cannot extend the input being read. The [writer](Dml/Insert/Writer.prg) appends the rows.
- **UPDATE and DELETE.** [Source planning](Dml/Planning/SourcePlanning.prg) narrows the search. The [target matcher](Dml/Execution/TargetMatcher.prg) checks visibility and qualification. A joined [UPDATE](Dml/Execution/Update.prg) uses the first qualifying source for each target. [DELETE](Dml/Execution/Delete.prg) can defer changes when other reads must still see the original rows. The [write target](Dml/Execution/WriteTarget.prg) handles driver checks and locking.
- **CREATE, ALTER and DROP.** [CREATE](Ddl/Create.prg) prepares columns, keys and rules. Persistent CREATE and SELECT INTO TABLE share [table staging](Storage/TableStage.prg). [ALTER](Ddl/Alter.prg) maps existing rows into the changed schema. [DROP](Ddl/Drop.prg) handles removal separately.

## Where to go next

| Task | Start here |
| --- | --- |
| Diagnose syntax or binding errors | [From syntax to a bound expression](Architecture.md#from-syntax-to-a-bound-expression) |
| Investigate missing rows with an index enabled | [Coverage and fallback](Architecture.md#coverage-and-fallback) |
| Trace a changed record position or index order | [State and ownership](Architecture.md#state-and-ownership) |
| Add a feature or change an existing operation | [Where to make a change](Architecture.md#where-to-make-a-change) |

Check the [VFP compatibility notes](../../XSharp.EmbeddedSQL.Tests/README.md) and [shared dialect rules](../../XSharp.EmbeddedSql.DialectTests/README.md) for caller-visible behavior. Run the [VO and FoxPro walkthroughs](../../../Tests/EmbeddedSql.Examples/README.md) to explore the SQL examples or see the [Embedded SQL tests](../../XSharp.EmbeddedSQL.Tests/) for individual cases. Use the [benchmarks](../../../Tests/EmbeddedSql.Benchmarks/) to measure a workload and the [validation guide](Architecture.md#validation-and-review) to choose the relevant checks.

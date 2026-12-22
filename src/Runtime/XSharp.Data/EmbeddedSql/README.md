# Embedded SQL architecture and development guide

Embedded SQL executes commands against X# work areas. The shared engine lives in [XSharp.Data](../XSharp.Data.xsproj). Its central coordinator, `SqlEngine`, connects parsed statements to the current data session, chooses how to read rows and directs results to their destination.

```mermaid
flowchart TB
    Fox["FoxPro commands<br/>XSharp.VFP"]
    Hosts["Shared SQL commands<br/>Other X# dialects"]
    subgraph Data["XSharp.Data"]
        Engine["SqlEngine<br/>Command dispatch"]
        Language["Parser, expressions<br/>and value semantics"] -.-> Engine
        Engine --> Read["SELECT<br/>Queries and results"]
        Engine --> Write["DML<br/>Row changes"]
        Engine --> Schema["DDL<br/>Schema changes"]
        Optimizer["Query optimizer<br/>Index candidates"] -.-> Read
        Optimizer -.-> Write
        Read --> Access["Sources and storage<br/>Work areas and cursors"]
        Write --> Access
        Schema --> Access
    end
    Fox ---> Engine
    Hosts ---> Engine
    Access --> Runtime["XSharp.Core and XSharp.RT<br/>Session and RDD contracts"]
    Runtime --> Drivers["XSharp.Rdd<br/>Database drivers"]

    classDef dialect fill:#E8EEFF,stroke:#6179AD,color:#1E335E
    classDef sql fill:#E3F5EF,stroke:#458673,color:#153F36
    classDef optimizer fill:#FFF1D6,stroke:#B47B26,color:#603C09
    classDef database fill:#EDF0F4,stroke:#78879C,color:#243449
    class Fox,Hosts dialect
    class Engine,Language,Read,Write,Schema,Access sql
    class Optimizer optimizer
    class Runtime,Drivers database
    style Data fill:transparent,stroke:#80958F
```

Solid arrows trace the main execution paths. Dotted arrows show supporting services. For example, the optimizer can use indexes to narrow the rows examined by SELECT, UPDATE and DELETE.

Both command routes converge in XSharp.Data. Queries (SELECT), row changes (DML) and schema changes (DDL) share its work areas and storage services. XSharp.Core and XSharp.RT provide the data session and driver contracts. XSharp.Rdd implements the database drivers.

For a new change, start with [where to make a change](#where-to-make-a-change). For a failing query, follow [statement execution](#statement-execution) and check [who owns the state](#state-and-ownership). The [VFP compatibility notes](../../XSharp.EmbeddedSQL.Tests/README.md) and [shared dialect rules](../../XSharp.EmbeddedSql.DialectTests/README.md) specify observable behavior and known differences.

- [Command entry points](#command-entry-points)
- [Source map](#source-map)
- [State and ownership](#state-and-ownership)
- [Statement execution](#statement-execution)
- [Optimizer decisions](#optimizer-decisions)
- [Where to make a change](#where-to-make-a-change)
- [Validation and review](#validation-and-review)

## Command entry points

Follow `SELECT` from the command header into the runtime. The two wrappers share execution and supply their own array output callback.

```mermaid
flowchart TD
    Fox["FoxProSql.xh"] --> VFP["XSharp.VFP<br/>__SqlSelect"]
    Shared["EmbeddedSql.xh"] --> Common["XSharp.Data<br/>__SqlSelectCommon"]
    VFP --> Dest["SqlEngine.SelectDestination"]
    Common --> Dest
    Dest --> Parse["ParseSqlSelect"]
    Parse --> Context["FoxSelectContext"]
    API["FoxEmbeddedSQL.ExecuteSelect"] --> Run["SqlEngine.ExecuteSelect"]
    Context --> Target["Cursor or temporary cursor for array and table output"]
    Target --> Run
```

- [FoxProSql.xh](../../../Common/FoxProSql.xh) routes FoxPro commands through [XSharp.VFP/SQL](../../XSharp.VFP/SQL/EmbeddedSql.prg). The [`FoxEmbeddedSQL` compatibility API](../../XSharp.VFP/SQL/EmbeddedSql.Compatibility.prg) also accepts an already parsed SELECT. Preserve VFP caller-local access, array handling and `_TALLY` when changing these wrappers.
- [EmbeddedSql.xh](../../../Common/EmbeddedSql.xh) routes shared commands through [EmbeddedSql.prg](EmbeddedSql.prg). [`SqlCommandPolicy.EnterCommon()`](Runtime/CommandPolicy.prg) scopes alias requirements, free-table rules, destination protection, driver choice and write checks. Disposing the scope restores the previous mode for nested calls.
- [`SQLParser.FromCommand`](../Parser/Sql/SQLParser.prg) handles macro expansion and tokenization for SQL text. Some forms, including `INSERT VALUES`, can pass values already evaluated by the host. Preserve that evaluation boundary.
- XSharp.Data references [Core](../../XSharp.Core/) and [RT](../../XSharp.RT/). It uses contracts such as `IRdd` and `DbStatementReads` to work with the data session. [Concrete RDDs](../../XSharp.Rdd/) implement physical operations. Keep the shared path usable without XSharp.VFP.

## Source map

Start in [XSharp.Data](../). The internal static `SqlEngine` in `XSharp.Data.Sql` and the public `QueryOptimizer` in `XSharp.Data.Query` are both partial classes. Use the directory map to find the part that owns a decision. Folder names describe responsibilities independently of namespace. For example, [`SqlAliasScope`](Expressions/AliasScope.prg) resolves names in nested queries. Its file lives under `Expressions` and its namespace is `XSharp.Parsers`.

This diagram follows SELECT from syntax to physical reads and writes. Other statements reuse the same expression and index services.

```mermaid
flowchart TD
    Syntax["Parser/Sql<br/>Statement and expression contexts"] --> Prep["Select<br/>Statement preparation"]
    Sources["Sources<br/>Aliases and work areas"] --> Prep
    Prep --> Expr["Expressions and Values<br/>Bindings and predicates"]
    Prep --> Access["Select/Access<br/>Row source and residual checks"]
    Expr --> Access
    Query["Query<br/>Index probes and candidates"] --> Access
    Access --> Run["Execution<br/>Position, join, filter and group"]
    Run --> Results["Results<br/>Project, order and finalize"]
    Results --> Storage["Storage<br/>Cursors and table files"]
    Run --> RDD["Core and RT contracts<br/>Concrete RDD operations"]
    Storage --> RDD
```

### Parsing and reusable query infrastructure

| Directory | Main types and responsibilities |
| --- | --- |
| [Parser](../Parser/) | [`XTokenType`](../Parser/TokenType.prg) and [`XTokenList`](../Parser/XTokenList.prg) provide shared token identities and promotion. |
| [Parser/Sql](../Parser/Sql/) | [`XSqlLexer`](../Parser/Sql/XSqlLexer.prg) recognizes tokens. `SQLParser` handles grammar across statement-specific files. [`SqlFunctionMetadata`](../Parser/Sql/FunctionMetadata.prg) describes SQL functions. |
| [Parser/Sql/Syntax](../Parser/Sql/Syntax/) | [`FoxSelectContext` and related statement contexts](../Parser/Sql/Syntax/Context.prg) describe clauses and sources. [`SqlExpressionContext`](../Parser/Sql/Syntax/Context.Expression.prg) and its subclasses describe expression structure. |
| [Query](../Query/) | [`QueryOptimizer`](../Query/QueryOptimizer.prg) analyzes predicates and produces candidates. [`QueryOptimizationPlan`](../Query/QueryOptimizationPlan.prg) carries per-table candidate bitmaps. [`SqlFunctionClassification`](../Query/SqlFunctionClassification.prg) supplies function properties used in planning. |
| [Query/Analysis](../Query/Analysis/) | These methods decompose [logical expressions](../Query/Analysis/QueryOptimizer.Logical.prg), match [targets](../Query/Analysis/QueryOptimizer.Targets.prg) and determine which terms indexes can cover. |
| [Query/Indexes](../Query/Indexes/) | [`SqlIndexHelper`](../Query/Indexes/SqlIndexHelper.prg) matches tags and supports traversal. [`SqlRangeBounds`](../Query/Indexes/IndexBounds.prg) describes ranges. [`SqlCdxProbe`](../Query/Indexes/SqlCdxProbe.prg) probes CDX spans. |
| [Query/Candidates](../Query/Candidates/) | [`SqlBitmapAccess`](../Query/Candidates/BitmapAccess.prg) coordinates adaptive index reads. [`RecordBitmap`](../Query/Candidates/RecordBitmap.prg) tracks matches. [Multi-table planning](../Query/Candidates/QueryOptimizer.MultiTable.prg) builds safe prefilters. |

### Inside EmbeddedSql

| Directory | Main types and responsibilities |
| --- | --- |
| [Runtime](Runtime/) | `SqlCommandPolicy` applies dialect rules. [`EmbeddedSqlRuntimeOptions`](Runtime/Options.prg) reads switches. [`SqlWorkarea` and `SqlWorkAreaScope`](Runtime/SqlWorkarea.prg) handle checked navigation and selection. |
| [Sources](Sources/) | [`SqlSelectSourceSet`](Sources/SourceSet.prg) acquires tables. [`SqlSourceBinding`](Sources/SourceBinding.prg) makes name changes reversible. This directory also handles duplicate sources, derived tables, views and [stability checks](Sources/SourceStability.prg). |
| [Expressions](Expressions/) | [`SqlExpressionAnalysis`](Expressions/Analysis.prg) collects `SqlExpressionFacts` about volatility, subqueries and NULL sensitivity. [`SqlFieldBinding`](Expressions/FieldBinding.prg) resolves fields. [`SqlExpressionExecutor`](Expressions/Compiler.prg) compiles expressions into [`SqlExpressionPlan`](Expressions/Evaluation.prg) nodes that evaluate values and predicates. |
| [Values](Values/) | [`SqlValue`](Values/SqlValue.prg) converts field values to SQL values. [Conversions](Values/Conversion.prg) coerce values for target fields. [`SqlKeySemantics`](Values/KeySemantics.prg) and [equality comparers](Values/EqualityComparers.prg) keep lookup and grouping keys consistent. |
| [Select](Select/) | [`SqlSelectExecutionState`](Select/Select.prg) connects a branch's sources, [preparation](Select/Preparation.prg), [execution](Select/Execution.prg) and output. [`ISqlSelectRowSource`](Select/RowSources.prg) defines the row-positioning contract. |
| [Select/Access](Select/Access/) | [`SqlSelectAccessPlan`](Select/Access/AccessPlan.prg) records the row source, remaining predicate work and fallback reason. [Bitmap](Select/Access/SelectBitmap.prg) and [ordered access](Select/Access/OrderedAccess.prg) specialize SELECT. |
| [Joins](Joins/) | [`SqlSelectJoinPlan`](Joins/JoinPlanning.prg) coordinates predicates and lookups. [`SqlJoinHashLookup`](Joins/HashLookup.prg) and [`SqlJoinIndexLookup`](Joins/IndexLookup.prg) find matches. [Join row sources](Joins/JoinRows.prg) position combinations and handle streaming. |
| [Aggregates](Aggregates/) | [`SqlSelectAggregationContext`](Aggregates/AggregationContext.prg) coordinates grouping. [`SqlAggregateGroup` and `SqlAggregateState`](Aggregates/AggregateState.prg) hold accumulated values. [Direct aggregates](Aggregates/DirectAggregates.prg) handle eligible shortcuts. |
| [Subqueries](Subqueries/) | [Preparation](Subqueries/Preparation.prg) determines when values are needed. [`SqlSubqueryResultStore`](Subqueries/Results.prg) holds results. [`SqlSubqueryCursorExecution`](Subqueries/CursorExecution.prg) manages nested SELECT output. |
| [Subqueries/Correlation](Subqueries/Correlation/) | [`SqlCorrelationScope`](Subqueries/Correlation/CorrelationScope.prg) connects outer aliases, rows and null extensions to [correlated evaluators](Subqueries/Correlation/CorrelatedEvaluators.prg). |
| [Results](Results/) | [`SqlSelectProjection`](Results/Projections.prg) describes an output expression. [`SqlSelectOutputPlan`](Results/OutputPlan.prg) tracks schema, target identity, buffers and row counts. [Ordering](Results/Ordering.prg) and [destinations](Results/Destinations.prg) handle final output. |
| [Dml](Dml/) | [`SqlDmlPlan` and `SqlDmlSources`](Dml/Dml.prg) coordinate target and source selection. [`SqlWriteTarget`](Dml/WriteTarget.prg) protects record changes. [INSERT](Dml/Insert.prg) has its own append path. |
| [Ddl](Ddl/) | [CREATE](Ddl/Create.prg), [ALTER](Ddl/Alter.prg) and [DROP](Ddl/Drop.prg) apply schema rules and orchestrate changes. [Constraint handling](Ddl/Constraints.prg) covers keys and checks. |
| [Storage](Storage/) | [`SqlDatabaseAdapter`](Storage/DatabaseAdapter.prg), [`SqlCursor`](Storage/Cursors.prg), [`SqlTableCatalog`](Storage/Catalog.prg) and [`SqlTableFiles`](Storage/TableFiles.prg) manage physical resources. [`SqlTableFileSwap`](Storage/TableMutation.prg) supports staged changes and recovery. |

## State and ownership

When adding state, first decide how long it must live and who releases it. A single parsed query can run again after an error. A callback can start another command or replace an alias while the current command is running.

| Lifetime | Owner | Invariant |
| --- | --- | --- |
| Parsed statement | Caller of `ParseSqlSelect` | Restore temporary names, join bindings and targets before returning. Keep RDD handles and execution buffers out of reusable syntax. |
| Command | `SqlCommandPolicy`, `SqlWorkAreaScope` and statement read scopes | Save the caller's state before switching mode or area. Preserve the command's documented selection, position and `_TALLY` effects. |
| Open sources | `SqlSelectSourceSet`, [`SqlSourceWorkAreaScope`](Sources/DuplicateSources.prg) and [`SqlDerivedTableScope`](Sources/DerivedTables.prg) | Borrow existing areas. Track newly opened RDD instances and temporary aliases separately. Undo bindings even if acquisition fails partway through. |
| SELECT branch | `SqlSelectExecutionState` | Keep the WHERE, join, access, aggregation and output plans together for this execution. Nested statements get their own state. |
| Current row or group within a branch | [`SqlExpressionEvaluationContext`](Expressions/EvaluationContext.prg), `SqlCorrelationScope` and [`SqlOuterJoinRuntimeState`](Joins/JoinPositioning.prg) | Reuse the contexts across rows. Position sources before reading fields, preserve inherited NULLs and refresh correlated values when the outer row or group changes. |
| Output | `SqlSelectOutputPlan` and `SqlOwnedCursor` | Check the actual RDD identity before replacing or closing a cursor. An alias can refer to a different object after a callback. |

[`ReleaseSqlSources`](Sources/SourceCleanup.prg) attempts each cleanup action even when another fails. Keep the original statement error visible alongside cleanup errors. Consult [record positioning](Runtime/RecordPosition.prg) before changing restoration. For example, unordered `TOP` intentionally stops on the last returned row.

## Statement execution

### SELECT

For a single branch, follow [`ExecuteSelect`](Select/Select.prg) into `ExecuteSelectCore`. The participants below name responsibilities, including methods that share the same partial class.

```mermaid
sequenceDiagram
    participant E as SqlEngine
    participant S as Sources
    participant P as Preparation
    participant R as Row source
    participant O as Results
    E->>S: Bind and open sources
    E->>O: Identify target
    opt Prepared join
        E->>R: Prepare join rows
        E->>S: Rebind after ON
        E->>O: Recheck target
    end
    E->>P: PrepareSelectExecution
    P->>R: Plan access
    P->>O: Prepare schema and buffers
    loop Ordinary row execution
        E->>R: MoveNext
        R-->>E: Sources positioned
        E->>E: Filter and group
        E->>O: Project, buffer or write results
    end
    alt Cursor output
        E->>O: Finish rows and check original target
        O->>S: Release branch sources
        O->>O: Publish cursor
    else Direct subquery result
        E->>O: Complete in memory
    end
    E->>S: Unwind remaining scopes
```

1. **Acquire.** Validate subqueries, check expression stability and enter the source scopes. Bind the destination before doing work that could disturb an existing cursor.
2. **Prepare.** `PrepareSelectExecution` establishes correlation and projection metadata. `PrepareSelectInput` builds the join, aggregation and access plans. `SqlSelectWherePlan` holds predicate facts, the candidate clause, the executable predicate and any ordered probe. Output preparation can create a cursor immediately when the field types are known. Dynamic projections can defer creation.
3. **Execute.** `ExecuteSelectPlan` can try ordered access or finish an eligible aggregate directly. In the general loop, a successful `MoveNext()` positions the RDDs on one row combination. `MaterializeSelectRows` evaluates outstanding predicates, handles grouping and projects values. Only SQL TRUE satisfies a predicate. Keep FALSE and UNKNOWN distinct when composing expressions.
4. **Publish.** [`FinalizeSelectExecution`](Results/Output.prg) finishes buffered rows, retaining ties at an ordered `TOP` cutoff. It checks a self-replacement target before releasing branch sources. It then verifies the write cursor, replaces the target if needed, selects and positions the result, and sets the tally. A direct subquery result bypasses cursor publication. On failure, close failed output according to ownership and unwind the source scopes.

[UNION](Select/Union.prg) executes branches with their own temporary destinations, reconciles [field definitions](Results/UnionSchema.prg) and applies the combined query's ordering and duplicate rules. Preserve the distinction between `UNION` and `UNION ALL`.

### Joins and subqueries

[`ExecuteJoinedSelect`](Select/JoinedSelect.prg) handles outer joins, nested join groups and eligible flat hash joins. It calls [`BuildLeftJoinRows`](Joins/OuterRows.prg), which can prepare materialized rows or a streaming source. A prepared source owns its ON checks. Evaluating them again in the general row loop could repeat user code.

Keep the original source owner alive while rebinding sources and the destination after join preparation. Joined and ordinary SELECTs converge on `ExecutePreparedSelect`. Avoid re-entering the same SELECT to process prepared join rows. [`JoinedTargetRetry`](../../XSharp.EmbeddedSQL.Tests/JoinEvaluationOrderTests.prg) shows why this matters. An ON failure during preparation leaves the existing cursor intact because replacement has yet to begin. A retry must evaluate each pair once, even with `TOP 1`.

```mermaid
sequenceDiagram
    participant O as Outer SELECT
    participant S as Preparation
    participant Q as Inner execution
    participant R as Result store
    O->>S: PrepareSubqueryExpression
    alt Reusable independent result
        S->>Q: Evaluate once
    else Correlated expression
        S-->>O: Defer evaluation
        O->>Q: Supply current row or group
    end
    alt Eligible in-memory evaluation
        Q->>R: Store result
    else Nested SELECT required
        Q->>Q: Set temporary target
        Q->>R: Return directly or via cursor
        Q->>Q: Clean up and restore
    end
    R-->>O: Supply the expression value
```

[Eligibility](Subqueries/Eligibility.prg) governs which evaluations may be skipped, shared or moved. Preserve scalar cardinality errors, empty sets, NULL-sensitive membership and the evaluation order of volatile expressions. [Correlation scans](Subqueries/Correlation/CorrelationScan.prg) and specialized probes must respect the enclosing scope. A nested SELECT is a separate query even when it reads the same physical table.

### INSERT, UPDATE and DELETE

```mermaid
sequenceDiagram
    participant C as Command
    participant P as DML preparation
    participant W as Write path
    participant D as RDD
    C->>P: Resolve target
    alt INSERT
        P->>P: Bind input rows
        P->>W: Map values
        W->>D: Validate and append
    else UPDATE or DELETE
        P->>P: Confirm matches
        P->>W: Change matched target
        W->>D: Lock as needed and write
        W->>D: Release owned locks
    end
    C->>C: Apply tally rules and unwind
```

- **INSERT.** `InsertValues` maps columns before `AppendSingleRow`. `InsertSelect` resolves the target first, materializes the source, then checks the target identity again before appending. Keep [array, object and memory-variable binding](Dml/InsertSources.prg) separate from the driver's validation and append operations. [VFP INSERT wrappers](../../XSharp.VFP/SQL/EmbeddedSql.Insert.prg) preserve the prior tally for single-row VALUES, FROM NAME and FROM MEMVAR. Batch forms can report a partial count after failure.
- **UPDATE and DELETE.** `ExecuteDml` resolves the target and [prepares sources](Dml/SourcePlanning.prg). [`JoinedDmlCandidates` and `MatchDmlSource`](Dml/JoinedCandidates.prg) separate possible targets from confirmed matches. [UPDATE](Dml/Update.prg) changes a matched target once. [DELETE](Dml/Delete.prg) uses comma-separated sources and defers deletion when other reads must still see the original rows.
- **Failure.** `SqlWriteTarget.WriteRecord` preserves caller-owned locks and handles driver-specific locking. Keep write and unlock errors observable. Restoring the previous tally after an error does not roll back earlier writes. See [failed SQL writes](../../XSharp.EmbeddedSQL.Tests/README.md#failed-sql-writes-on-dbfvfp) for the applicable guarantees.

### Result destinations and schema changes

[`SelectDestination`](Results/Destinations.prg) chooses the publication path. Ordinary cursor replacement can close an existing target once replacement starts. A self-replacing query stages its result so it can still read its source. `INTO ARRAY` and `INTO TABLE` use `ExecuteSelectIntoTemporaryCursor`. When the query returns no rows, the caller's array remains unchanged. See [replacement failures](../../XSharp.EmbeddedSQL.Tests/README.md#sql-targets-and-failed-result-replacement).

```mermaid
sequenceDiagram
    participant C as SQL command
    participant S as Staging
    participant F as Table file swap
    participant D as Work areas and catalog
    C->>S: Stage schema or rows
    C->>F: InstallNewTable
    F->>F: Prepare, check and install
    C->>D: Open result and update catalog if needed
    alt Success
        C->>F: CommitBackups
    else Failure during publication
        C->>F: Check commit state before rollback
        C->>D: Restore areas when safe
    end
```

`CreatePersistentTable` and [`CopySelectCursorToTable`](Storage/SelectIntoTable.prg) share the install step. Each owns its preparation and completion rules. ALTER and DROP have distinct paths. [`RecoverTableMutation`](Storage/TableMutation.prg) coordinates SQL cleanup and recovery with Core's [`DbTableFileSwap`](../../XSharp.Core/RDD/DbTableFileSwap.prg). Respect the commit state and retain files needed for [pending recovery](../../XSharp.EmbeddedSQL.Tests/README.md#schema-change-recovery).

## Optimizer decisions

A candidate set identifies **which records might qualify**. A SELECT access plan also determines **how to visit them and what remains to be evaluated**. Keep those decisions separate. UPDATE, DELETE and correlated subqueries can reuse candidate work without adopting a SELECT output strategy.

```mermaid
flowchart TD
    Facts["Expression facts and source state"] --> Safe{"Safe to prune?"}
    Safe -->|No| Scan["General scan"]
    Safe -->|Yes| Index["Match terms to tags and bounds"]
    Index --> Coverage{"Usable coverage?"}
    Coverage -->|None| Scan
    Coverage -->|Candidates| Check["Evaluate full WHERE"]
    Coverage -->|Partial proof| Residual["Evaluate residual predicate"]
    Coverage -->|Exact proof| Exact["Use matches or eligible direct count"]
    Scan --> Check
    Check --> Result["Qualifying rows or aggregate"]
    Residual --> Result
    Exact --> Result
```

### Coverage and fallback

- **Eligibility.** [Expression safety](Expressions/ExpressionSafety.prg) and `SqlSourceStability` protect evaluation order and data visibility. Check the rules for the specific strategy. Active filters, relations, orders, sharing, transaction overlays, volatile output and per-row subqueries can invalidate an otherwise useful index.
- **Access.** `SqlIndexHelper` matches compatible keys. `SqlBitmapAccess` can choose point reads, bounded ranges or broader traversal. Intersect safe restrictions for `AND`. For `OR`, account for every branch before excluding a record. Only negate a set when the handling of unknown values is proven correct.
- **Coverage.** `QueryOptimizationPlan.CandidateBitmaps` holds prefilters for table combinations. Keep the full predicate unless a separate proof permits removing terms. For SELECT, `SqlSelectBitmapResult` distinguishes candidates, partial coverage, exact matches and direct counts. `SqlSelectAccessPlan.RequiresWhereEvaluation` tells the execution loop whether a check remains. For instance, `SqlSelectOrRows` checks the residual branch for rows outside the set of proven matches.
- **Join and aggregate shortcuts.** [Join order](Joins/JoinOrder.prg), `SqlJoinHashLookup` and `SqlJoinIndexLookup` affect which pairs are visited. Preserve ON evaluation, unmatched rows and duplicate matches. Direct counts, extrema and correlated reuse each require their own eligibility checks.
- **Retry.** An ordered probe can avoid sorting or stop early for `TOP`. If `TryAdaptiveTop` abandons a trial, it restores the prior row source and discards provisional results. `RunOrderedTrial` can rebuild the access plan without repeating the trial. See [`TopAndTies`](../../XSharp.EmbeddedSQL.Tests/OrderedAccessTests.prg).
- **Read errors.** An empty span, an unavailable optimization and a failed read have different outcomes. Return no matches for a proven empty span, fall back when coverage is uncertain and propagate an actual read failure. Follow `SqlWorkarea.RunIndexProbe` for checked navigation and restoration.

### Worked example

[`CompoundPredicateTests.IntersectRanges`](../../XSharp.EmbeddedSQL.Tests/CompoundPredicateTests.prg) uses the [broad range fixture](../../XSharp.EmbeddedSQL.Tests/BroadRangeTests.prg) with 1,024 records. The `byid` tag indexes `Id`. The unindexed `Extra` field holds `Id % 2`.

```sql
SELECT COUNT(*) FROM broad_rows
    WHERE Extra = 0 AND Id > 10
    INTO CURSOR broad_out
```

1. The index covers `Id > 10`. This leaves 1,014 candidates.
2. The residual `Extra = 0` keeps the 507 even IDs. A direct count of the range would give the wrong answer.
3. The aggregate produces **one row containing 507**, so `_TALLY` is 1. The test checks the same result and source position with both tag directions and with optimizations disabled.
4. With optimization enabled, `BroadRangePlans` and `PartialBitmapPlans` each increase once. `RangeCountPlans` stays unchanged. Check counter deltas around the statement so earlier queries cannot satisfy the assertion.

[`SqlOptimizationDiagnostics`](Runtime/OptimizationDiagnostics.prg) records engine choices and [`QueryOptimizerDiagnostics`](Runtime/QueryOptimizerDiagnostics.prg) records optimizer work. `EmbeddedSqlRuntimeOptions` reads the AppContext switches `XSharp.VFP.EmbeddedSql.DisableOptimizations` and `XSharp.VFP.EmbeddedSql.DisableOutOfScopeJoinWorkAreaCompatibility`. The second switch affects compatibility behavior. Keep it independent of optimization comparisons.

## Where to make a change

Start at the narrowest owner. Trace existing callers before introducing a helper. The last column identifies regression cases to add alongside the intended behavior.

| Change | Start here | Also check |
| --- | --- | --- |
| New syntax | `Parser/Sql` and its syntax contexts | Keyword used as an identifier, malformed input, existing host command translation |
| Scalar function | Function metadata, expression compilation and [result inference](Results/FunctionInference.prg) | Arity, NULLs, type and width, volatile arguments, availability without VFP |
| Indexed predicate | `Query/Analysis`, `Query/Indexes` and `Query/Candidates`, then `Select/Access` | Partial coverage, missing tags, duplicate keys, visibility and disabled optimization |
| Join strategy | `Joins` planning, [streaming eligibility](Joins/StreamingEligibility.prg) and row sources | Empty inputs, null extension, duplicate matches, callback order and failures |
| Aggregate | [Aggregate planning](Aggregates/AggregatePlanning.prg), group state and result schema | Empty groups, NULLs, overflow, HAVING and direct-path parity |
| Correlated subquery | `Subqueries/Correlation` and result preparation | Repeated keys, NULLs, cardinality errors, outer position and invalidated reuse |
| New destination | `Results` for routing and schema, `Storage` for physical publication | Existing targets, source collisions, empty results and failures during replacement |
| INSERT | [Append path](Dml/Insert.prg) and [input forms](Dml/InsertSources.prg) | Host-evaluated values, inserting from the target itself, NULL rejection, partial batches and tally |
| UPDATE or DELETE | `Dml` source planning, predicates and write target | Multiple matches, partial failure, caller locks, record position and tally |
| Dialect rule | Host wrapper and `SqlCommandPolicy` | Nested calls, open aliases, array callbacks and driver selection |
| Schema or file change | `Ddl` validation and `Storage` mutation | Companion files, catalog entries, lock conflicts and recovery after interruption |

### Keep responsibilities local

- Extend a partial class in the file that owns the operation when the method coordinates existing state. Introduce a dedicated type when it owns a resource, an invariant or an independently reusable algorithm. Split files when their responsibilities change for different reasons.
- Share the common operation where callers agree on semantics. For example, CREATE and SELECT INTO TABLE share installation while retaining distinct staging rules. Keep unrelated helpers out of `SqlEngine` and avoid a new abstraction for each query shape.
- Match `XTokenType` instead of comparing token text. Use the parser's promotion mechanism for context-sensitive words. Follow `TryPromoteIdentifier` where a keyword can be a name. Keep binding, execution and index selection out of grammar code.
- Reuse [expression traversal](Expressions/Traversal.prg), [validation](Expressions/Validation.prg) and comparison rules. A pure function may still need the host macro compiler, and its arguments can be volatile. Preserve three-valued logic, short-circuiting, numeric conversions, string padding and collation.
- Use `OUT VAR`, typed locals, typed arrays for fixed sizes and `List<T>` for variable sizes. Reserve `USUAL` and X# `ARRAY` for values or interfaces that require them. Move stable work outside row loops. Measure before adding caches, pooled buffers or specialized paths.
- Prefer existing work-area scopes and checked RDD operations to alias expressions. Use `USING VAR` or `TRY ... FINALLY` to restore temporary state. Respect the driver's error contract. In DBF driver code, follow the existing [`_dbfError()` path](../../XSharp.Rdd/Dbf/RddExtensions.prg). Preserve the reported error at the SQL boundary.
- Keep shared behavior compatible with other dialects and drivers. Record deliberate VFP differences in the compatibility notes. Update this guide when ownership or an execution path changes.

## Validation and review

| Evidence | How to obtain it |
| --- | --- |
| SQL behavior | Extend [XSharp.EmbeddedSQL.Tests](../../XSharp.EmbeddedSQL.Tests/) with positive, boundary and negative cases. [Parity tests](../../XSharp.EmbeddedSQL.Tests/SqlParityTests.prg) replay checked-in VFP results. [Differential tests](../../XSharp.EmbeddedSQL.Tests/DifferentialTests.prg) compare seeded queries. |
| Optimizer behavior | Run both enabled and disabled cases. Assert results, errors and side effects before checking strategy and fallback counters. See [optimizer contracts](../../XSharp.EmbeddedSQL.Tests/OptimizerContractTests.prg). |
| Failure safety | Cover [parsed query reuse](../../XSharp.EmbeddedSQL.Tests/SourceBindingTests.prg), [read faults](../../XSharp.EmbeddedSQL.Tests/RddReadFailureTests.prg), [failed writes](../../XSharp.EmbeddedSQL.Tests/DmlFailureTests.prg) and [schema recovery](../../XSharp.EmbeddedSQL.Tests/DdlRecoveryTests.prg) where relevant. Retry the same operation after the fault. |
| Extended checks | Set `XSHARP_SQL_STRESS=1` for larger differential, parser and resource checks. See [SQL verification](../../XSharp.EmbeddedSQL.Tests/README.md#verifying-sql-compatibility) for the fixtures and [transaction verification](../../XSharp.EmbeddedSQL.Tests/README.md#transaction-verification) for the separate transaction settings. |
| Shared commands | The [dialect project](../../XSharp.EmbeddedSql.DialectTests/XSharp.EmbeddedSql.DialectTests.xsproj) selects its host with `SqlDialect`. Cover affected hosts among `VO`, `Vulcan`, `XBaseNet`, `XPP` and `Harbour`. |
| Performance | Add a representative case to [FoxEmbeddedSql.Benchmarks](../../../Tests/FoxEmbeddedSql.Benchmarks/) for expected improvements. Use [`--list` and `--filter`](../../../Tests/FoxEmbeddedSql.Benchmarks/Program.prg) to select workloads. Compare original and changed Release builds with identical inputs, warmups and iterations. Check allocations and median times. Repeat noisy results with the run order reversed. |

### Review checklist

- [ ] The change lives with its owner and reuses equivalent paths.
- [ ] Parsed statements remain reusable. Temporary resources, locks, work areas and index orders have explicit owners.
- [ ] Results, metadata, ordering, errors, record positions and `_TALLY` match the intended behavior.
- [ ] Optimizations have a correctness argument, a safe fallback and tests that exercise both paths.
- [ ] The affected SQL tests pass on `net47` and `net8.0`. Test and benchmark projects build without warnings using matching compiler, header and runtime versions.
- [ ] The diff contains only relevant changes. Compatibility notes and architecture links remain accurate.

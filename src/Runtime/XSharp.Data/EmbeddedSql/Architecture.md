# Embedded SQL architecture and development guide

New to the engine? Start with [Getting Started with Embedded SQL Architecture](README.md) for a guided tour of a SELECT.

Embedded SQL runs statements against X# work areas. In [XSharp.Data](../XSharp.Data.xsproj), `SqlEngine` coordinates statement execution. The optimizer identifies index candidates, and the execution plans decide which rows to read, check and publish.

```mermaid
flowchart TB
    Fox["FoxPro commands<br/>XSharp.VFP"]
    Hosts["Shared SQL commands<br/>Other X# dialects"]
    subgraph Data["XSharp.Data"]
        Engine["SqlEngine<br/>Dispatch and statement lifetime"]
        Language["Syntax, binding and<br/>value semantics"] -.-> Engine
        Engine --> Read["SELECT<br/>Row sources and results"]
        Engine --> Write["DML<br/>Row changes"]
        Engine --> Schema["DDL<br/>Schema changes"]
        Optimizer["Query optimizer<br/>Candidates and coverage"] -.-> Read
        Optimizer -.-> Write
        Read --> Access["Runtime, sources and storage<br/>Work areas, cursors and files"]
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
- [Source map](#source-map) and [three paths to trace](#three-paths-to-trace)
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

- [FoxProSql.xh](../../../Common/FoxProSql.xh) routes FoxPro commands through [XSharp.VFP/SQL](../../XSharp.VFP/SQL/EmbeddedSql.prg). The [`FoxEmbeddedSQL` compatibility API](../../XSharp.VFP/SQL/EmbeddedSql.Compatibility.prg) also accepts an already parsed SELECT. The wrappers preserve VFP caller-local access, array handling and `_TALLY`. The DML wrappers also identify the stock lock callbacks through `SqlCommandPolicy.EnterFoxDml`.
- [EmbeddedSql.xh](../../../Common/EmbeddedSql.xh) routes shared commands through [EmbeddedSql.prg](EmbeddedSql.prg). [`SqlCommandPolicy.EnterCommon()`](Runtime/CommandPolicy.prg) scopes alias requirements, free-table rules, destination protection, driver choice and write checks. Disposing the scope restores the previous mode for nested calls.
- [`SQLParser.FromCommand`](../Parser/Sql/SQLParser.prg) handles macro expansion and tokenization for SQL text. Some forms, including `INSERT VALUES`, can pass values already evaluated by the host. Preserve that evaluation boundary.
- XSharp.Data references [Core](../../XSharp.Core/) and [RT](../../XSharp.RT/). It uses contracts such as `IRdd` and `DbStatementReads` to work with the data session. [Concrete RDDs](../../XSharp.Rdd/) implement physical operations. Keep the shared path usable without XSharp.VFP.

### RDD capabilities

An open work area can supply SELECT without a SQL registration. It must provide ordinary IRdd schema, value and navigation operations, including stable record numbers and position restoration. SQL snapshots duplicate references when independent readers are unavailable. [MemoryRows.prg](../../XSharp.EmbeddedSql.DialectTests/MemoryRows.prg) shows a fileless source, writable driver and storage stage.

Register optional guarantees once, before executing SQL. [SqlRddDrivers](Runtime/RddCapabilities.prg) uses the concrete type. Register each subclass separately. Identical registrations are safe to repeat and conflicting ones fail. A SQL registration does not register a name with the work-area manager.

```xsharp
RegisteredRDD.Add(RegisteredRDD{"MYROWS", TYPEOF(MyRows)})
SqlRddDrivers.Register(TYPEOF(MyRows), SqlRddCapabilities.AutoOpen | ;
    SqlRddCapabilities.StableFields | SqlRddCapabilities.Insert)
```

| Capability | Contract |
|---|---|
| AutoOpen | The default RDD can open named sources read-only. Closed write targets also require permission for the operation. |
| IndependentReaders | A shared source can flush and reopen its full path read-only with independent navigation. |
| Sequential | The source can restart at the first row, reports an exact count and supports forward skips. SQL copies all rows before execution and returns the reader to the saved row. |
| Insert, Update, Delete | Shared commands can perform each declared operation on a writable area. Write grants all three. Implement the corresponding append, field, delete, flush and shared locking operations. |
| StableFields | Repeated reads are interchangeable and physical counts and record numbers are reliable. SQL may omit or reuse reads. Filters, relations, sharing and transactions still constrain eligibility. |
| TypedSeek | The driver provides accurate order metadata, coverage counts, ordinary typed seeks including soft and last seeks, and ordered skips in both directions. SQL verifies eligible orders before use. |

For shared CREATE TABLE and SELECT INTO TABLE, call `SqlRddDrivers.RegisterStorage(TYPEOF(MyRows), factory)`. The factory receives the requested name, alias and field definitions. Reject unsupported schemas before allocating resources. Return an `ISqlTableStage` with an empty private work area under that alias. SQL populates, flushes and positions it. `Publish()` must atomically create the destination and refuse replacement. `Dispose()` cleans up an unpublished stage or leaves the published area open. The provider owns recovery, including cleanup if the factory throws. This API covers free tables without database rules, keys, explicit code pages or durable schema journaling.

For DBFMEMO and DBFMEMOCDX, SQL uses the native DBV format when no storage factory is registered. The classic table writer stages and installs the DBF and DBV together. It checks for an existing DBV before staging and again before installation because the same path can hold an independent DBFBLOB file. This output adapter leaves FoxPro locking and cursor storage unchanged.

DBFNTX and opted-in drivers can use simple ascending, complete, unscoped, nonunique orders on dates and whole numeric fields up to nine digits. SQL retains the predicate after candidate selection. Equality, IN, ranges and index joins use typed keys. SQL falls back for unsupported key shapes or values. Binary keys, CDX ranges and NULL probes require the separate `IDbIndexCapabilities` contract.

## Source map

Use the maps to follow a command through [XSharp.Data](../). Jump to the [directory tables](#parsing-and-reusable-query-infrastructure) to find a file, or see [how the pieces fit together](#how-the-pieces-fit-together) to trace a decision across components.

**Solid arrows** show the main paths. **Dotted arrows** connect supporting services to the code that uses them. A query can skip steps such as grouping or an index lookup.

### From command to work area

```mermaid
flowchart TB
    Parse["Parse SQL text<br/>Parser/Sql"] --> Run["Run the statement<br/>SqlEngine"]
    Scope["Policy and cleanup<br/>Runtime and Execution"] -.-> Run
    Bind["Bind names and values<br/>Expressions and Values"] -.-> Run
    Run --> Read["Read rows<br/>Select"]
    Run --> Write["Change rows<br/>Dml"]
    Run --> Schema["Change schema<br/>Ddl"]
    Keys["Find candidate rows<br/>Query and Access"] -.-> Read
    Keys -.-> Write
    Read --> Output["Build the result<br/>Results"]
    Output --> Files["Manage cursors and tables<br/>Storage"]
    Schema --> Files
    Write --> Areas["Work area operations<br/>Runtime and RDD contracts"]
    Files --> Areas

    classDef sql fill:#E3F5EF,stroke:#458673,color:#153F36
    classDef optimizer fill:#FFF1D6,stroke:#B47B26,color:#603C09
    classDef database fill:#EDF0F4,stroke:#78879C,color:#243449
    class Parse,Bind,Run,Read,Write,Schema,Output sql
    class Keys optimizer
    class Scope,Files,Areas database
```

SELECT and joined UPDATE share [key binding](Access/KeyBinding.prg) and can use the same lookup to find matching records. SELECT projects values into a result. UPDATE chooses the first qualifying source for each target and writes through the target work area. DDL uses the storage layer to stage and install schema changes.

### Inside a SELECT branch

```mermaid
flowchart TB
    Bind["Bind sources and names<br/>Sources and Expressions"] --> Prep["Prepare one branch<br/>Select/Preparation.prg"]
    Facts["Predicate analysis<br/>Query and Optimization"] -.-> Plan
    Prep --> Plan["Choose a row source<br/>Select/Access"]
    Join["Plan and traverse joins<br/>Joins"] -.-> Plan
    Plan --> Walk["Scan or try index order<br/>Select/Execution"]
    Lookup["Candidate lookups<br/>Access"] -.-> Join
    Lookup -.-> Plan
    Nested["Correlated values<br/>Subqueries/Correlation"] -.-> Check
    Walk --> Check["Check remaining predicates<br/>Select/Execution/Scan.prg"]
    Buffers["Buffers and spill files<br/>Temporary"] -.-> Group
    Check --> Group["Accumulate groups<br/>Aggregates"]
    Check --> Project["Project and order rows<br/>Results"]
    Group --> Project
    Buffers -.-> Project
    Project --> Publish["Finish the result<br/>Results/ResultCollector.prg"]

    classDef sql fill:#E3F5EF,stroke:#458673,color:#153F36
    classDef optimizer fill:#FFF1D6,stroke:#B47B26,color:#603C09
    classDef database fill:#EDF0F4,stroke:#78879C,color:#243449
    class Bind,Prep,Walk,Join,Check,Group,Project,Publish sql
    class Facts,Plan,Lookup optimizer
    class Buffers,Nested database
```

The map groups responsibilities. [Wildcard expansion](Results/Expansion.prg) precedes [naming](Results/ProjectionNames.prg) and [binding](Results/Binding.prg). A [prepared join](Select/JoinedSelect.prg) can build rows before ordinary branch preparation. A [direct aggregate](Aggregates/DirectAggregates.prg) can bypass the row loop. Correlated expressions can also run during projection or group evaluation. See the [SELECT sequence](#select) for execution order.

**Find a component**

- [Parser and query optimizer](#parsing-and-reusable-query-infrastructure) / [Statement infrastructure](#statement-infrastructure) / [Expressions and values](#expressions-and-sql-semantics)
- [Optimization and shared access](#optimization-and-shared-access) / [SELECT and relational operators](#select-and-relational-operators)
- [Results and data modification](#results-and-data-modification) / [Storage and diagnostics](#storage-and-diagnostics)

### Parsing and reusable query infrastructure

| Location | Responsibility | Start here |
| --- | --- | --- |
| [Parser](../Parser/) | Recognize tokens and promote identifiers to keywords according to context. | [`XTokenType`](../Parser/TokenType.prg), [`XTokenList`](../Parser/XTokenList.prg) |
| [Parser/Sql](../Parser/Sql/) | Tokenize commands and parse statements with separate [expression](../Parser/Sql/Expressions/) and [DDL](../Parser/Sql/Ddl/) grammar. Share function arity and ownership with the expression compiler. | [`XSqlLexer`](../Parser/Sql/XSqlLexer.prg), [`SQLParser`](../Parser/Sql/SQLParser.prg), [Command macros](../Parser/Sql/CommandMacros.prg), [FROM tree](../Parser/Sql/FromTree.prg), [`SqlFunctionMetadata`](../Parser/Sql/FunctionMetadata.prg) |
| [Parser/Sql/Syntax](../Parser/Sql/Syntax/) | Represent statements, clauses and expressions. Literal nodes decode quoted strings for evaluation, sizing and grouping. | [`FoxSelectContext`](../Parser/Sql/Syntax/Context.prg), [`SqlExpressionContext`](../Parser/Sql/Syntax/Context.Expression.prg) |
| [Query](../Query/) | Analyze predicates and return candidate bitmaps for each table. Expose function classification through the public API. | [`QueryOptimizer`](../Query/QueryOptimizer.prg), [`QueryOptimizationPlan`](../Query/QueryOptimizationPlan.prg), [`SqlFunctionClassification`](../Query/SqlFunctionClassification.prg) |
| [Query/Analysis](../Query/Analysis/) | Split logical terms, match index targets and bind points, ranges and intervals. Track which predicates an index proves. | [Logical terms](../Query/Analysis/QueryOptimizer.Logical.prg), [Targets](../Query/Analysis/QueryOptimizer.Targets.prg), [Seek keys](../Query/Analysis/QueryOptimizer.SeekKeys.prg), [`SqlSelectIndexTerms`](../Query/Analysis/SelectIndexTerms.prg), [Bounds](../Query/Analysis/SelectBounds.prg) |
| [Query/Indexes](../Query/Indexes/) | Match tags, evaluate [index predicates](../Query/Indexes/Predicates/), describe ranges and probe CDX spans. | [`SqlIndexHelper`](../Query/Indexes/SqlIndexHelper.prg), [`SqlRangeBounds`](../Query/Indexes/IndexBounds.prg), [`SqlCdxProbe`](../Query/Indexes/SqlCdxProbe.prg) |
| [Query/Candidates](../Query/Candidates/) | Choose adaptive index reads and combine safe restrictions for multiple tables. | [`SqlBitmapAccess`](../Query/Candidates/BitmapAccess.prg), [Compound probes](../Query/Candidates/CompoundProbes.prg), [`RecordBitmap`](../Query/Candidates/RecordBitmap.prg), [Multi-table planning](../Query/Candidates/QueryOptimizer.MultiTable.prg) |

### Inside EmbeddedSql

Folder names describe responsibilities independently of namespace. For example, [`SqlAliasScope`](Expressions/Binding/AliasScope.prg) belongs to `XSharp.Parsers`. The internal `SqlEngine` in `XSharp.Data.Sql` and the public `QueryOptimizer` in `XSharp.Data.Query` are partial classes. Follow the links to the part that owns the decision.

#### Statement infrastructure

| Location | Responsibility | Start here |
| --- | --- | --- |
| [EmbeddedSql](./) | Route shared commands to the engine under the caller's dialect policy. | [Command wrappers](EmbeddedSql.prg) |
| [Runtime](Runtime/) | Apply dialect and driver rules. Read runtime settings. | [`SqlCommandPolicy`](Runtime/CommandPolicy.prg), [`SqlRddDrivers`](Runtime/RddCapabilities.prg), [`EmbeddedSqlRuntimeOptions`](Runtime/Options.prg) |
| [Runtime](Runtime/) | Select work areas, navigate records and restore positions and index orders. | [`SqlWorkarea`](Runtime/SqlWorkarea.prg), [`SqlOrderScope`](Runtime/SqlWorkarea.prg), [`SqlRecordPosition`](Runtime/RecordPosition.prg) |
| [Runtime](Runtime/) | Classify errors and retain failures while releasing independent resources. The optimizer shares these rules. | [`SqlErrors`](Runtime/Errors.prg), [`SqlCleanup`](Runtime/Cleanup.prg) |
| [Execution](Execution/) | Release statement resources. Bind nested SELECT targets and transfer cursor ownership to the caller. | [`SqlStatementResources`](Execution/StatementResources.prg), [`SqlNestedSelectExecution`](Execution/NestedSelect.prg) |
| [Sources](Sources/) | Open or borrow tables and undo temporary name changes. | [`SqlSelectSourceSet`](Sources/SourceSet.prg), [`SqlSourceBinding`](Sources/SourceBinding.prg) |
| [Sources](Sources/) | Give repeated references independent readers, materialize derived tables and expand views. | [Duplicate readers](Sources/DuplicateReader.prg), [Derived tables](Sources/DerivedTables.prg), [Views](Sources/Views.prg) |
| [Sources](Sources/) | Position records or tuples and determine when field reads and probes are stable. | [`SqlRowPosition`](Sources/RowAccess.prg), [`SqlSourceStability`](Sources/SourceStability.prg) |

#### Expressions and SQL semantics

| Location | Responsibility | Start here |
| --- | --- | --- |
| [Expressions](Expressions/) | Resolve aliases across nested scopes and bind field references. | [`SqlAliasScope`](Expressions/Binding/AliasScope.prg), [`SqlFieldBinding`](Expressions/Binding/FieldBinding.prg) |
| [Expressions](Expressions/) | Identify literals, volatility, subqueries and NULL sensitivity. Cache branch facts and check whether evaluation can be skipped. | [`SqlExpressionAnalysis`](Expressions/Analysis/Analysis.prg), [`SqlQueryFacts`](Expressions/Analysis/QueryFacts.prg), [`SqlExpressionSafety`](Expressions/Analysis/ExpressionSafety.prg) |
| [Expressions](Expressions/) | Compile values and predicates. Evaluate the resulting nodes with the current row, subqueries and dialect rules. | [`SqlExpressionExecutor`](Expressions/Compilation/Compiler.prg), [`SqlExpressionPlan`](Expressions/Plan.prg), [Values](Expressions/Evaluation/Evaluation.prg), [Predicates](Expressions/Evaluation/Predicates.prg), [`SqlDialectEvaluator`](Expressions/DialectEvaluator.prg) |
| [Expressions](Expressions/) | Evaluate compiled operations. Keep argument and membership caches local to each execution. | [Comparison](Expressions/Evaluation/Comparison.prg), [Membership](Expressions/Evaluation/MembershipEvaluation.prg), [Functions](Expressions/Evaluation/FunctionEvaluation.prg), [Macros](Expressions/Evaluation/MacroEvaluation.prg) |
| [Values](Values/) | Convert RDD values to SQL values and coerce them for target fields. | [`SqlValue`](Values/SqlValue.prg), [Conversions](Values/FieldConversion.prg) |
| [Values](Values/) | Define compatible keys, equality and ordering for lookups, groups and results. | [`SqlKeySemantics`](Values/KeySemantics.prg), [Equality comparers](Values/EqualityComparers.prg) |
| [Metadata](Metadata/) | Validate arguments and infer field types, dimensions and nullability. Only the sampler temporarily positions records for inference. | [`SqlProjectionValidation`](Metadata/Validation.prg), [`SqlFieldInference`](Metadata/FieldInference.prg), [`SqlFunctionInference`](Metadata/FunctionInference.prg), [`SqlMetadataSampler`](Metadata/Sampler.prg) |

#### Optimization and shared access

| Location | Responsibility | Start here |
| --- | --- | --- |
| [Optimization](Optimization/) | Check whether expressions can be reused, decide which strategies are eligible and estimate temporary index cost. | [`SqlExpressionReuse`](Optimization/Reuse.prg), [`SqlOptimizationEligibility`](Optimization/Eligibility.prg), [`SqlTemporaryIndexPlan`](Optimization/TemporaryIndexPlan.prg) |
| [Access](Access/) | Combine restrictions and collect records in the order required by each consumer. | [`SqlCandidateBitmaps`](Access/CandidateBitmaps.prg), [`SqlCandidateRecords`](Access/CandidateRecords.prg), [`SqlCandidateWalk`](Access/CandidateWalk.prg) |
| [Access](Access/) | Return candidate identifiers in input order. Switch from an index to a hash lookup when the replacement succeeds. | [`SqlCandidates`](Access/Candidates.prg), [`SqlAdaptiveLookup`](Access/AdaptiveLookup.prg) |
| [Access](Access/) | Identify equality operands and expose keys for filtering or intersection when available. | [`SqlEqualityKeyFieldPair`](Access/EqualityKeys.prg), [`ISqlKeySource`](Access/KeySource.prg) |
| [Access/Physical](Access/Physical/) | Seek matching records in an existing order or probe a sparse set of distinct keys. | [`SqlIndexLookup`](Access/Physical/IndexLookup.prg), [`SqlKeyProbe`](Access/Physical/KeyProbe.prg) |
| [Access/Hash](Access/Hash/) | Build ordered match lists or counts for equality keys. Support first-match writes and key intersection. | [`SqlHashLookup`](Access/Hash/HashLookup.prg) |
| [Access/Temporary](Access/Temporary/) | Bind equality and range terms. Build or reuse a sorted index over records or materialized tuples. | [`SqlTemporaryBinding`](Access/Temporary/TemporaryBinding.prg), [`SqlTemporaryIndexStore`](Access/Temporary/TemporaryIndexStore.prg), [`SqlTemporaryIndex`](Access/Temporary/TemporaryIndex.prg) |
| [Access/Temporary](Access/Temporary/) | Probe each consumer's bounds or combine repeated literal probes into a filter bitmap. | [`SqlTemporaryLookup`](Access/Temporary/TemporaryLookup.prg), [`SqlTemporaryFilter`](Access/Temporary/TemporaryFilter.prg) |

#### SELECT and relational operators

| Location | Responsibility | Start here |
| --- | --- | --- |
| [Select](Select/) | Acquire sources, prepare one branch and coordinate ordinary or joined execution. | [`SqlSelectExecutionState`](Select/Select.prg), [Joined SELECT](Select/JoinedSelect.prg), [Preparation](Select/Preparation.prg), [Execution](Select/Execution.prg) |
| [Select/Access](Select/Access/) | Choose a row source and record fallback reasons. Keep any WHERE terms that still need evaluation. | [`SqlSelectAccessPlan`](Select/Access/AccessPlan.prg), [Bitmap selection](Select/Access/SelectBitmap.prg), [Predicate coverage](Select/Access/Coverage.prg) |
| [Select/Access](Select/Access/) | Check index order, ranges and TOP eligibility. A temporary index can restrict the input to a prefix with ties. | [`SqlOrderedAccess`](Select/Access/OrderedAccess.prg), [`SqlTemporaryOrder`](Select/Access/TemporaryOrder.prg) |
| [Select/Execution](Select/Execution/) | Position each row combination and apply outstanding ON, WHERE and row-level HAVING checks. | [`ISqlSelectRowSource`](Select/Execution/RowSources.prg), [`SqlSelectScan`](Select/Execution/Scan.prg), [`SqlRowQualification`](Select/Execution/Scan.prg) |
| [Select/Execution](Select/Execution/) | Try ordered access, track visits and stop after the cutoff group. Discard provisional rows if a trial fails its cost test. | [`SqlOrderedExecution`](Select/Execution/OrderedTrial.prg), [`SqlSelectIndexRows`](Select/Execution/OrderedRows.prg) |
| [Select/Union](Select/Union/) | Run branches with separate targets, reconcile schemas and apply ordering and duplicate rules at UNION boundaries. | [`SqlUnionPlan`](Select/Union/Branch.prg), [`SqlUnionExecution`](Select/Union/Execution.prg), [`SqlUnionSchema`](Select/Union/Schema.prg), [`SqlUnionCollector`](Select/Union/Collector.prg), [Ordering](Select/Union/Ordering.prg) |
| [Joins/Planning](Joins/Planning/) | Determine which sources each operand can see and where NULL extension is possible. Bind ON predicates and choose a join order. | [`SqlJoinTreeAnalysis`](Joins/Planning/JoinTreeAnalysis.prg), [`SqlJoinPredicate`](Joins/Planning/Predicates.prg), [`SqlJoinOrder`](Joins/Planning/JoinOrder.prg) |
| [Joins/Planning](Joins/Planning/) | Choose a lookup for each step and check whether the join can stream. | [`SqlSelectJoinPlan`](Joins/Planning/JoinPlanning.prg), [Step planning](Joins/Planning/StepPlanning.prg), [Index selection](Joins/Planning/IndexSelection.prg), [Hash planning](Joins/Planning/HashPlanning.prg), [Streaming rules](Joins/Planning/StreamingEligibility.prg) |
| [Joins/Execution](Joins/Execution/) | Traverse flat and grouped joins, combine tuples and record ON matches before WHERE can reject them. | [`SqlFlatJoin`](Joins/Execution/OuterRows.prg), [Grouped traversal](Joins/Execution/GroupedRows.prg), [`SqlJoinTuples`](Joins/Execution/JoinTuples.prg), [`SqlJoinStep`](Joins/Execution/JoinStep.prg) |
| [Joins/Execution](Joins/Execution/) | Supply the next combination from a two-table cursor, a streaming step or a materialized set of rows. | [Two-table](Joins/Execution/TwoTableRows.prg), [Streaming](Joins/Execution/StreamingRows.prg), [Buffered](Joins/Execution/BufferedRows.prg) |
| [Joins/Positioning](Joins/Positioning/) | Track NULL-extended tables and restore the records visible to out-of-scope references in ON. | [`SqlOuterJoinRuntimeState`](Joins/Positioning/JoinPositioning.prg), [`SqlJoinSnapshot`](Joins/Positioning/JoinSnapshot.prg) |
| [Aggregates](Aggregates/) | Plan grouping and aggregate slots. Use direct counts or endpoints when the plan proves they are safe. | [Analysis](Aggregates/Analysis.prg), [Planning](Aggregates/AggregatePlanning.prg), [`SqlAggregatePlan`](Aggregates/Plans.prg), [Direct reads](Aggregates/DirectAggregates.prg) |
| [Aggregates](Aggregates/) | Accumulate values in each `SqlAggregateGroup`. Pass bitmap counts and source bounds to direct aggregate readers. | [`SqlAggregateExecution`](Aggregates/Execution.prg), [`SqlAggregateAccess`](Aggregates/Execution.prg), [`SqlAggregateState`](Aggregates/AggregateState.prg), [`SqlGroupStore`](Aggregates/StoredGroups.prg) |
| [Subqueries](Subqueries/) | Prepare results, bind quantified lookups and choose in-memory evaluation or nested SELECT. Refresh values at the required row or group. | [Preparation](Subqueries/Preparation.prg), [`SqlSubqueryResultStore`](Subqueries/Results.prg), [In-memory plans](Subqueries/InMemoryPlan.prg), [Accumulation](Subqueries/InMemoryAccumulator.prg) |
| [Subqueries](Subqueries/) | Collect direct results or manage a nested cursor, temporary files and work area restoration. | [`SqlSubqueryCollector`](Subqueries/Collector.prg), [`SqlSubqueryCursorExecution`](Subqueries/CursorExecution.prg) |
| [Subqueries/Correlation](Subqueries/Correlation/) | Carry outer bindings and NULL extensions into nested queries. Choose an evaluator or memoize results by key. | [`SqlCorrelationScope`](Subqueries/Correlation/CorrelationScope.prg), [`SqlCorrelationPlanner`](Subqueries/Correlation/Planning.prg), [Evaluators](Subqueries/Correlation/CorrelatedEvaluators.prg), [Memoization](Subqueries/Correlation/Memoization.prg) |
| [Subqueries/Correlation](Subqueries/Correlation/) | Bind ordered key pairs and the residual predicate. Share scans and aggregates only for compatible keys and stable sources. | [`SqlCorrelationBinding`](Subqueries/Correlation/CorrelationBinding.prg), [`SqlCorrelationScan`](Subqueries/Correlation/CorrelationScan.prg), [Shared aggregates](Subqueries/Correlation/SharedAggregates.prg) |

#### Results and data modification

| Location | Responsibility | Start here |
| --- | --- | --- |
| [Results](Results/) | Apply cursor names and aliases. [Widen fields](Metadata/FieldWidening.prg) for conditional and UNION outputs. Apply projection precision before DISTINCT or ordering by output columns. | [`SqlCursorSchema`](Storage/CursorSchema.prg), [`SqlSelectProjection`](Results/Projections.prg), [`SqlSelectOutputPlan`](Results/OutputPlan.prg) |
| [Results](Results/) | Collect distinct rows, order results, enforce TOP and preserve the original order within ties. | [`SqlResultCollector`](Results/ResultCollector.prg), [Indexed ties](Results/OrderedResults.prg), [Sorting and TOP](Results/Ordering.prg) |
| [Results](Results/) | Route output, resolve deferred schemas and check cursor identity before publication. Capture raw subquery values when required. | [Destinations](Results/Destinations.prg), [`SqlResultWriter`](Results/ResultWriter.prg), [Finalization](Select/Select.prg) |
| [Dml](Dml/) | Resolve targets and plan source access for UPDATE and DELETE. | [`SqlDmlPlan`](Dml/Dml.prg), [`SqlDmlSources`](Dml/Execution/SourceMatches.prg), [Source planning](Dml/Planning/SourcePlanning.prg), [Predicates](Dml/Planning/Predicates.prg), [Joined candidates](Dml/Planning/CandidatePlanning.prg) |
| [Dml](Dml/) | Check visibility, find the first qualifying source and protect each write. The source planner gives the join its own branch when candidate restrictions differ from WHERE. UPDATE and DELETE own write timing and position restoration. | [`SqlDmlTargetMatcher`](Dml/Execution/TargetMatcher.prg), [`SqlWriteTarget`](Dml/Execution/WriteTarget.prg), [UPDATE](Dml/Execution/Update.prg), [DELETE](Dml/Execution/Delete.prg), [Deferred deletes](Dml/Execution/DeleteBuffer.prg) |
| [Dml](Dml/) | Prepare INSERT input, map columns and append rows. | [INSERT](Dml/Insert/Insert.prg), [Input forms](Dml/Insert/InputBinding.prg), [`SqlInsertWriter`](Dml/Insert/Writer.prg) |
| [Ddl](Ddl/) | Validate keys and constraints and coordinate schema changes. | [CREATE](Ddl/Create.prg), [ALTER](Ddl/Alter.prg), [DROP](Ddl/Drop.prg), [Constraints](Ddl/Constraints.prg), [Rules](Ddl/Rules.prg), [Schema transformation](Ddl/SchemaChange.prg) |

#### Storage and diagnostics

[Temporary](Temporary/) holds intermediate data for one statement. [Storage](Storage/) manages cursors and table files.

| Location | Responsibility | Start here |
| --- | --- | --- |
| [Temporary/Storage](Temporary/Storage/) | Share the statement memory budget, own scratch files and encode spilled records. | [`SqlTemporaryStorage`](Temporary/Storage/TemporaryStorage.prg), [`SqlSpillFile`](Temporary/Storage/SpillFile.prg), [`SqlTemporaryRecordCodec`](Temporary/Storage/TemporaryRecordCodec.prg) |
| [Temporary/Buffers](Temporary/Buffers/) | Retain typed rows and tuples at stable positions for later access. | [`SqlStoredRows`](Temporary/Buffers/StoredRows.prg), [`SqlTupleRows`](Temporary/Buffers/ValueRows.prg) |
| [Temporary/Hash](Temporary/Hash/) | Store key buckets, match chains, sets and spill partitions. | [`SqlHashIndex`](Temporary/Hash/HashIndex.prg), [`SqlHashEntry`](Temporary/Hash/HashMatches.prg), [`SqlKeySet`](Temporary/Hash/HashSet.prg), [`SqlDiskHash`](Temporary/Hash/DiskHash.prg) |
| [Temporary/Ordering](Temporary/Ordering/) | Sort in memory or merge external runs and expose ordered slots. | [`SqlSortedIndex`](Temporary/Ordering/SortedIndex.prg), [`SqlExternalSorter`](Temporary/Ordering/ExternalSorter.prg), [`SqlDiskSortedIndex`](Temporary/Ordering/DiskSortedIndex.prg) |
| [Storage](Storage/) | Manage cursors, database access and table catalog entries. | [`SqlCursor`](Storage/Cursors.prg), [`SqlDatabaseAdapter`](Storage/DatabaseAdapter.prg), [`SqlTableCatalog`](Storage/Catalog.prg) |
| [Storage](Storage/) | Stage table files, publish them and recover interrupted replacements. | [`SqlTableFiles`](Storage/TableFiles.prg), [`SqlTablePublication`](Storage/TablePublication.prg), [`SqlTableFileSwap`](Storage/TableMutation.prg) |
| [Diagnostics](Diagnostics/) | Report optimizer work, selected strategies, fallback and resource use. Counters observe decisions without influencing them. | [`QueryOptimizerDiagnostics`](Diagnostics/QueryOptimizerDiagnostics.prg), [`SqlOptimizationDiagnostics`](Diagnostics/OptimizationDiagnostics.prg) |

### How the pieces fit together

When a result looks wrong, find the last decision that was still correct. A lookup can return exactly the right candidates and the statement can still mishandle duplicates, NULLs or ordering.

| Question | Where the decision passes to the next component |
| --- | --- |
| Which rows might match? | [Query](../Query/) analyzes predicates and index coverage. [Access](Access/) exposes restrictions and matching record numbers or tuple positions to consumers. |
| Which path will SELECT use? | [Optimization](Optimization/) checks eligibility and estimates temporary index costs. [Select/Access](Select/Access/) chooses the row source and records what remains to check. |
| Who restores state? | [Execution](Execution/) manages statement resources and nested targets. [Select/Execution](Select/Execution/) closes each scan attempt and restores its index order. |
| Which join pairs survive? | [Planning](Joins/Planning/) binds ON and selects a lookup. [Execution](Joins/Execution/) visits pairs and tracks matches for outer joins. [Positioning](Joins/Positioning/) maintains NULL extension and saved work area positions. |
| Can a sorted index be reused? | [Access/Temporary](Access/Temporary/) checks the source, record list, count and key prefix. [Temporary](Temporary/) stores keys and row positions in memory or on disk. |
| Where does ordered TOP stop? | The [index walk](Select/Execution/OrderedRows.prg) finishes the cutoff key group. The [collector](Results/ResultCollector.prg) restores [tie order](Results/OrderedResults.prg) and includes ties at the cutoff. |
| Who publishes a result? | [Results](Results/) defines the schema, checks destination identity and coordinates publication. [Storage](Storage/) manages the underlying cursors and table files. |

#### Three paths to trace

1. **Indexed SELECT with a residual predicate.** In the [worked example](#worked-example), the index proves `Id > 10` for 1,014 records. [Coverage](Select/Access/Coverage.prg) retains `Extra = 0`. The [scan](Select/Execution/Scan.prg) passes 507 records to COUNT. Counting the index range directly would skip that check.
2. **Joined UPDATE with duplicate keys.** In [`CompactDmlTests.Residuals`](../../XSharp.EmbeddedSQL.Tests/CompactDmlTests.prg), the [target matcher](Dml/Execution/TargetMatcher.prg) calls [`MatchDmlSource`](Dml/Planning/CandidatePlanning.prg). It visits [candidates](Access/Candidates.prg) in source order. For the first target, `Qty < Delta` rejects 1 and accepts 9 before reaching 7. Keeping just the first tuple per key would lose the correct match.
3. **Ordered TOP with a retry.** In [`OrderedAccessTests.TopAndTies`](../../XSharp.EmbeddedSQL.Tests/OrderedAccessTests.prg), a descending trial finds two rows and then encounters a long gap. [`SqlOrderedProgress`](Select/Execution/OrderedRows.prg) signals abandonment. [`TryAdaptiveTop`](Select/Execution/OrderedTrial.prg) restores the saved source and clears the provisional rows. The retry returns IDs 1024, 1023, 382 and 381 exactly once each.

### From syntax to a bound expression

[Column validation](Expressions/Binding/Validation.prg) and [scalar inference](Metadata/ScalarInference.prg) borrow or open tables through [SqlSchemaSources](Sources/SourceSet.prg). The scope closes only its own sources and restores the original work area.

1. **Parse and decode.** Keep syntax in `Parser/Sql`. Use `SqlLiteralExpressionContext.DecodeString` for the value of a quoted string. Use `SqlExpressionAnalysis` to recognize signed, parenthesized and NULL literals without evaluating user code.
2. **Choose a traversal.** [`SqlBranchExpressions.Any`](Expressions/Analysis/Traversal.prg) visits one SELECT branch. Its callback receives the expression and whether the clause can refer to a projection alias. Analysis accepts a residual WHERE and visits TOP. Validation checks ORDER BY before ON to preserve the first error. [View expansion](Sources/Views.prg) follows subqueries in projections, WHERE, HAVING, ON and ORDER BY. It skips TOP and GROUP BY, where SELECT does not prepare subquery results. Callers handle recursion through nested scopes, derived tables and UNION. Track active views along the current recursion path to catch cycles while allowing sibling references.
3. **Bind names.** Use `SqlAliasScope` for lexical lookup. Search explicit aliases across scopes before matching underlying table names from the innermost scope out. Duplicate readers retain the original table name for lookup. In FoxPro SELECT, a physical qualifier hidden by an alias and a qualified outer work area in a nested projection or HAVING read the starting record. `SqlSourceWorkAreaScope` owns the temporary row and its execution-only field bindings. A DML target cannot use that fallback. Local fields take precedence over conflicting output aliases in GROUP BY, HAVING and ORDER BY. Only use the open-work-area fallback in contexts that allow it. Keep the special `m.` qualifier distinct from a bound alias. Syntax compatibility methods delegate runtime lookup to the binding layer.
4. **Compile and evaluate.** Use `SqlExpressionExecutor.CompileValue` for projections and assignments and `CompilePredicate` for filters and joins. Both use the same expression facts to choose direct fields, SQL operations or host macros. The compiler and field inference use [`SqlDialectEvaluator`](Expressions/DialectEvaluator.prg) for dialect-specific arithmetic. Its stateless FoxPro subclass isolates temporary VFP compatibility rules. Keep host macros as the default and route affected index bounds through the same expression compiler. `IsKnownNullPropagatingFunction` identifies calls that need SQL planning and nullable result inference. `FunctionNullMode` chooses who handles NULL once per call plan. The FoxPro runtime handles LEFT, RIGHT, SPACE, PADL, PADR, PADC, STR and REPLICATE after SQL evaluates each argument once and normalizes NIL to NULL. For STR, PADL, PADR and PADC, both the prepared evaluator and its row-time fallback call the qualified nullable functions explicitly. This keeps SQL NULL propagation independent of ordinary macro binding. SQL still checks STR and REPLICATE dimensions for typed NULL operands and uses the input width for padding when a safe sample contains NULL. The per-plan [expression cache](Expressions/Evaluation/ExpressionCache.prg) keeps reusable argument arrays separate from completed literal lists and membership lookups. Optimized SELECT plans reuse a private argument array for each prepared call. Each row supplies fresh values in argument order. The array becomes available for reuse only after evaluation succeeds. Other dialects continue to propagate SQL NULL before invoking these functions. Predicate compilation checks declared operands and the evaluator validates dynamic values when reached. IIF and ICASE evaluate conditions in order and only evaluate the chosen result. [`SqlGroupExpression.Matches`](Aggregates/GroupExpressions.prg) identifies a group key by structure and binding. Redundant parentheses are harmless. Operand order, decoded string case and cast options matter. Comparing rendered SQL can conflate different expressions.

### Dialect and result boundaries

`SqlExpressionEvaluationContext` captures the stateless [dialect evaluator](Expressions/DialectEvaluator.prg) when a plan is built. [Dialect metadata](Metadata/DialectMetadata.prg) handles field inference and sampling. The base policy retains host operators. Only `XSharpDialect.FoxPro` selects `SqlVfpDialectEvaluator`. Keep execution state, samples and field bindings off both this singleton and reusable syntax nodes.

`SqlExpressionDefinition` pairs an operand with its inferred field during preparation. Its natural width can differ from a DBF storage width. Integer evaluation is tracked separately from numeric scale, so a zero-scale CAST can retain its width inside ABS. Use `SqlFunctionInference.Operand` for arithmetic and function operands. `ProjectionField` finalizes the output dimensions, including for UNION schema checks. `BindProjection` applies scalar or membership rules and retains the conversion for row processing. Dynamic results use the same output limits when the first value establishes a type.

`SqlFunctionInference.InsideConstant` marks a constant arithmetic subtree. The FoxPro evaluator applies `ConstantOperand` once where the enclosing expression consumes that subtree. This keeps `1/3+0` at its literal scale and gives `id+(1/3+0)` the precision selected by SET DECIMALS. Exact integer quotients remain integral. `NumericAggregate` shares the column rules for inferred and sampled results.

For an operator override, check the whole path. `RequiresToken` and `RequiresOperand` keep an enclosing macro from bypassing the SQL node. `BindOperation` supplies the implementation after SQL NULL propagation. `ArithmeticField` and `PreserveFloatScale` describe the projected result. `ValidateArithmetic` can detect errors before a scan or a write. Invariant index bounds must use the same semantics as residual predicates.

The FoxPro policy handles Date and DateTime offsets in days and seconds respectively, divisor-signed modulo for both spellings, powers and Float/Double projection precision. Review these overrides when host semantics change. Keep host scalar functions in the runtime unless SQL needs control of evaluation order or SQL-specific behavior. For unqualified FoxPro runtime calls, the macro compiler ranks applicable XSharp.VFP overloads first. It falls back to XSharp.Core and XSharp.RT when no FoxPro overload accepts the arguments. For example, `MOD(-5,3)` uses the FoxPro function even though Core has an exact integer overload. With `/fox2+`, known FoxPro functions bypass parenthesized array lookup. The macro compiler parses `INT(expression)` as a FoxPro function call and keeps the explicit `INT(_CAST, expression)` conversion. SQL still owns the column definition for a host result. `NumericResult` derives ROUND precision, VAL and mathematical function definitions from the operand, dimension sample and SET DECIMALS. `NumericFunctionField` uses the input definition for INT and preserves Currency for INT, FLOOR and CEILING. ASC uses width 4, HOUR, MINUTE and SEC use 3, and SIGN and non-Currency FLOOR and CEILING use 20. `AggregateOperand` distinguishes the width and scale used in a larger expression from the standalone aggregate column. Keep the aggregate value unrounded until projection. FoxPro Numeric and Float projection rounds three additional decimal places before the final field scale when Decimal can represent the precision. The host ROUND function retains its own semantics.

`CharacterField` in `Metadata/CharacterInference.prg` combines declared text widths with safe dimension samples from `SqlMetadataSampler.TrySample`. Sampling uses physical record one independently of filtering and restores the source position. Deterministic host functions may contribute dimensions. The FoxPro policy uses declared text widths for LEN during sizing. Scalar subqueries preserve actual lengths when a slice can be empty, exceed its source, or vary by row. Only FoxPro result preparation enables host callbacks. `SqlProjectionSamples` separates required definition evaluation from recursive nullability inspection. Explicit CAST nullability stops that inspection. Samples live for one projection. Pass its SqlFunctionInference context through all child expressions with `Argument`. A new context inside an expression would lose the blank record used by a correlated scalar or the callback samples for that projection. A correlated subquery keeps its binding on the execution-owned result so subsequent scans do not repeat preparation. Validation and speculative plans never opt into callbacks. Expressions that cannot be sampled safely retain dynamic resolution.

| Boundary | Responsibility |
| --- | --- |
| Expression | Evaluate the selected branch once. Predicates, group keys, function arguments and aggregate inputs consume the expression value. An explicit CAST controls its own conversion. |
| Projection | Apply the result type, width and scale before DISTINCT, ordering by an output column and publishing the result. A scalar subquery delivers a projected value. Membership keeps its own comparison rules. |
| Storage | The cursor writer maps output values to the physical fields. The RDD owns byte encoding and decoding. Check both the expression and a cursor round trip when diagnosing loss of precision or padding. |

For a FoxPro UNION, widening Character to Varchar preserves existing blanks. Ordering and duplicate removal can ignore those blanks without rewriting the value. `SqlSubqueryValueCapture` retains single-column Varchar subquery values through branch conversion and final ordering. A materialized cursor or derived table still depends on the RDD returning the stored length.

`SqlProjectionBinder.BindProjection` prepares a `SqlProjectionBinding` for each output expression. It carries the column definition, conversion and optional membership type. Keep unknown metadata separate from incompatible branches. Both can require a runtime value, but only the latter establishes a conflict between known types. Cursor projections, in-memory subqueries and correlated lookups call `Project` at the same boundary.

For conditional metadata, `SqlMetadataSampler.PreferredArgument` can inspect physical record one independently of WHERE. In FoxPro, a correlated scalar samples blank inner fields. Each UNION arm determines correlation independently, including when a shared outer scope protects its work areas. Conditional selection and character sizing share `CanSample`. In FoxPro, both can use arithmetic and pure scalar functions if every child is safe and all fields resolve to one stable source. Sampling restores the position. Never call user functions, read a subquery or evaluate an unused branch just to choose a column definition. Preserve runtime inference when safe sampling is unavailable. `SqlVfpDialectMetadata.ConditionalField` chooses the projected type and requests a value check when needed. A dynamic conditional binds to the first non-NULL value during projection, before DISTINCT and ordering. The output plan can publish that column later, after buffering. A scalar UNION branch collects projected values before cardinality checks. Grouped queries check stable conditional results even on groups rejected by HAVING. A `SqlProjectionError` during scalar preparation stops a staged UPDATE before its first write.

## State and ownership

When adding state, first decide how long it must live and who releases it. A single parsed query can run again after an error. A callback can start another command or replace an alias while the current command is running.

| Lifetime | Owner | Invariant |
| --- | --- | --- |
| Parsed statement | Caller of `ParseSqlSelect` | Restore temporary names, join bindings and targets before returning. Keep RDD handles and execution buffers out of reusable syntax. |
| Command | `SqlCommandPolicy`, `SqlWorkAreaScope` and statement read scopes | Save the caller's state before switching mode or area. Preserve the command's documented selection, position and `_TALLY` effects. |
| Open sources | `SqlSelectSourceSet`, [`SqlSourceWorkAreaScope`](Sources/DuplicateSources.prg) and [`SqlDerivedTableScope`](Sources/DerivedTables.prg) | Borrow existing areas. Track each owned reader by its data session and RDD instance. Undo bindings even if acquisition fails partway through. |
| SELECT branch | `SqlSelectExecutionState` | Keep the WHERE, join, access, aggregation and output plans together for this execution. Prepare grouped output after aggregate slots are final. Use the same projection, HAVING and ORDER BY plans across groups. Correlated subqueries in aggregate arguments read each input row. Grouped output and its aliases share one refresh per subquery and group. Nested statements get their own state. |
| Current row or group within a branch | [`SqlExpressionEvaluationContext`](Expressions/Evaluation/EvaluationContext.prg), `SqlCorrelationScope` and [`SqlOuterJoinRuntimeState`](Joins/Positioning/JoinPositioning.prg) | Reuse the contexts across rows. Position sources before reading fields, preserve inherited NULLs and refresh correlated values when the outer row or group changes. |
| Lookup | The join, DML or subquery consumer | Dispose an owned [hash lookup](Access/Hash/HashLookup.prg) after its last probe. [Adaptive lookup](Access/AdaptiveLookup.prg) owns its replacement hash. Consume borrowed matches before probing again. |
| Temporary index | [`SqlCorrelationScope`](Subqueries/Correlation/CorrelationScope.prg) and [`SqlTemporaryIndexStore`](Access/Temporary/TemporaryIndexStore.prg) | Child scopes share the parent store. Consumers borrow a sorted index and keep their own bounds and match lists. The statement owns the storage budget and scratch files. |
| Ordered scan attempt | [`SqlSelectIndexRows`](Select/Execution/OrderedRows.prg) and [`SqlResultCollector`](Results/OrderedResults.prg) | The walker tracks visits and the cutoff key. The collector owns projected rows and reusable tie slots and discards provisional rows before a retry. The scan restores the order on every exit. |
| Output | `SqlResultCollector`, `SqlResultWriter` and [`SqlOwnedCursor`](Storage/Cursors.prg) | [Schema resolution](Results/ResultSchema.prg) can delay [cursor creation](Results/ResultDestination.prg). Check the owning session and the actual RDD before closing a temporary cursor. Check target identity again before replacing it. A callback can reuse the same alias. |

[`SqlStatementResources.Release`](Execution/StatementResources.prg) coordinates branch cleanup. [`SqlCleanup`](Runtime/Cleanup.prg) collects failures while independent cleanup actions continue. When the statement and cleanup both fail, report the statement error first and retain the cleanup errors. Consult [record positioning](Runtime/RecordPosition.prg) before changing restoration. For example, unordered `TOP` intentionally stops on the last returned row.

For index work, choose the scope that owns the state.

| Operation | Scope and responsibility |
| --- | --- |
| Acquire an optimizer source | [`SqlOptimizerWorkAreaScope`](../Query/Indexes/OptimizerWorkArea.prg) tracks a newly opened reader or captures the borrowed area's order, position, FOUND and filter. Failed entry also unwinds acquired resources. |
| Probe a selected index | [`SqlWorkarea.RunIndexProbe`](Runtime/SqlWorkarea.prg) selects the area and restores position and FOUND. If the caller requests a tag, the probe also owns the order switch. |
| Temporarily focus a tag | `SqlOrderScope` captures the previous order before attempting a switch. It checks the active order and handles drivers that change focus before reporting failure. Procedural switches raise order notifications. Direct probes stay silent and reuse one request within the scope. |
| Set the final order of a new reader or table | `SqlWorkarea.SetOrderChecked` verifies the resulting focus. Cursor cloning and key creation use this path. |

## Statement execution

### SELECT

[`SqlEngine.ExecuteSelect`](Select/Select.prg) owns the statement resources and dispatches UNION. Each individual branch gets a fresh `SqlSelectExecutionState`. Its `Execute` method acquires the sources and binds the destination before choosing ordinary or joined execution. The diagram shows an ordinary row scan. An ordered trial can fill the result buffer early, and an eligible aggregate can complete without visiting individual rows.

```mermaid
sequenceDiagram
    participant E as SqlSelectExecutionState
    participant R as Sources
    participant S as Scan
    participant O as Results
    E->>R: Open and bind sources
    E->>O: Identify target
    opt Prepared join
        E->>R: Build join rows and rebind
        E->>O: Recheck target
    end
    E->>E: Prepare branch and access plan
    E->>O: Prepare schema and buffers
    E->>E: Select ordered or ordinary access
    E->>S: Bind row source and remaining checks
    loop For each qualifying row
        E->>S: Request next match
        S->>R: Position next candidate
        S->>S: Check predicates and skip rejected rows
        S-->>E: Return qualifying row
        alt Aggregate input
            E->>E: Accumulate group values
        else Ordinary output row
            E->>O: Collect or emit values
        end
    end
    E->>S: Release traversal and restore order
    alt Cursor output
        E->>O: Finish rows and verify target
        O->>R: Close newly opened sources
        O->>O: Publish cursor
    else Direct subquery result
        E->>E: Mark subquery prepared
    end
    E->>R: Unwind remaining scopes
```

1. **Acquire.** Validate subqueries, check expression stability and enter the source scopes. Bind the destination before doing work that could disturb an existing cursor.
2. **Prepare.** [`SqlSelectExecutionState.Prepare`](Select/Preparation.prg) establishes correlation and projection metadata. `PrepareSelectInput` builds the join, aggregation and access plans. `SqlQueryFacts` analyzes WHERE before direct field binding and caches output volatility, TOP volatility and join stability for this branch. `SqlSelectWherePlan.Bind` prepares subqueries, the candidate clause and the executable predicate. `SqlOrderedPlan` carries the range and probe across an ordered trial and its fallback. The branch binds HAVING and grouped projections after TOP, before the output plan binds ORDER BY. Known field types allow immediate cursor creation. Dynamic projections can defer it.
3. **Choose the execution path.** [`ExecuteSelectPlan`](Select/Execution.prg) asks [`SqlOrderedExecution`](Select/Execution/OrderedTrial.prg) to handle ordered trials and select the final source. A successful TOP trial has already buffered its rows. An abandoned trial follows the [retry path](#three-paths-to-trace). Otherwise, `PrepareCandidateScan` handles count-only joins, direct aggregates and access diagnostics.
4. **Qualify candidates.** [`SqlSelectScan.MoveNext`](Select/Execution/Scan.prg) advances the row source, selects the primary work area and calls `SqlRowQualification.Matches`. It keeps searching until a combination passes the remaining ON, WHERE and row-level HAVING checks. SELECT and DML share [bound WHERE evaluation](Expressions/Evaluation/BoundWhere.prg). Only SQL TRUE qualifies. Keep FALSE and UNKNOWN distinct when composing expressions.
5. **Consume rows.** `MaterializeSelectRows` accumulates groups, collects subquery values or projects rows for buffering or immediate output. [`SqlResultCollector.PrepareDistinct`](Results/ResultCollector.prg) chooses single-value or row tracking. `SqlResultCollector.EmitGroups` handles buffered and streaming groups. The collector keeps ordered rows across scan completion so the writer can resolve a deferred schema before sorting. Each call to `MaterializeWithOrder` closes its scan in a `FINALLY` block, including on early return or read failure.
6. **Finish the branch.** [`FinalizeSelectExecution`](Select/Select.prg) finishes buffered rows with TOP ties, validates a replacement target and releases branch sources. The writer verifies the cursor, replaces the target if needed, positions the result and sets the tally. On failure, close owned output and unwind the source scopes.

Direct subqueries bypass cursor publication. [`SqlSubqueryCollector.Complete`](Subqueries/Collector.prg) transfers collected values or checks scalar cardinality. A successful EXISTS can stop at the first qualifying row. [`SqlSubqueryCursorExecution.RecordDirectOutput`](Subqueries/CursorExecution.prg) then records the execution for diagnostics. In-memory plans keep the original predicate for endpoint retries and pass only the current residual to the scan. The accumulator transfers completed values and releases untransferred rows.

[UNION](Select/Union/Execution.prg) executes branches with their own temporary destinations, reconciles [field definitions](Select/Union/Schema.prg) and applies the combined query's ordering and duplicate rules. Preserve the distinction between `UNION` and `UNION ALL`.

### Joins and subqueries

[`ExecuteJoinedSelect`](Select/JoinedSelect.prg) handles outer joins, nested join groups and eligible flat hash joins. It calls [`SqlJoinExecution.ForSelect`](Joins/Execution/OuterRows.prg), which can prepare materialized rows or a streaming source. [The join result](Joins/Execution/JoinResult.prg) owns the source until the scan takes it. A prepared source owns its ON checks. Evaluating them again in the general row loop could repeat user code.

[Predicate binding](Joins/Planning/Predicates.prg) compiles ON once and retains expressions that need correlated refresh. [`SqlJoinStep`](Joins/Execution/JoinStep.prg) records a match as soon as ON succeeds. A later WHERE rejection cannot turn that pair into an unmatched outer row. [Streaming eligibility](Joins/Planning/StreamingEligibility.prg) excludes ON checks that require correlated refresh or [work area snapshots](Joins/Positioning/JoinSnapshot.prg).

[Join tuples](Joins/Execution/JoinTuples.prg) contain one record number per source, with zero for an unmatched source. [`SqlRowPosition`](Sources/RowAccess.prg) restores the relevant inputs before evaluation. A final step can send a tuple directly to a DML consumer. Copy a borrowed tuple before retaining it beyond the callback.

The [join planner](Joins/Planning/JoinPlanning.prg) coordinates [candidate filtering](Joins/Planning/CandidatePlanning.prg), [streaming eligibility](Joins/Planning/StreamingEligibility.prg) and lookup selection. The lookup planner builds physical and hash lookups using [index eligibility](Joins/Planning/IndexEligibility.prg) and [sampling](Joins/Planning/IndexSampling.prg). `SqlJoinExecution.ForDml` preserves physical order and can send tuples directly to the write path. `ForSelect` may retry a reordered join once before any row has been emitted.

A flat join can materialize a prefix before streaming later steps. [`SqlFlatJoinPlan`](Joins/Planning/FlatJoinPlan.prg) keeps the effective source order, bound predicates, first input and null-extension state together after any reordering. `MaterializeJoinStep` tracks unmatched rows and supports a final DML consumer. `DeferredJoinStep` captures its own source index and postpones lookup preparation until a left row is available. For nested join groups, [lookup planning](Joins/Planning/GroupedJoin.prg) follows the parsed tree. [Recursive traversal](Joins/Execution/GroupedRows.prg) owns the child buffers until each parent has consumed them.

Keep the original source owner alive while rebinding sources and the destination after join preparation. Joined and ordinary SELECTs converge on `ExecutePreparedSelect`. Avoid re-entering the same SELECT to process prepared join rows. [`JoinedTargetRetry`](../../XSharp.EmbeddedSQL.Tests/JoinEvaluationOrderTests.prg) shows why this matters. An ON failure during preparation leaves the existing cursor intact because replacement has yet to begin. A retry must evaluate each pair once, even with `TOP 1`.

```mermaid
sequenceDiagram
    participant O as Outer SELECT
    participant S as Preparation
    participant Q as Inner execution
    participant R as Result store
    O->>S: SqlSubqueryPreparation.PrepareExpression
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

[`SqlSubqueryPreparation`](Subqueries/Preparation.prg) walks expressions in evaluation order and shares the refresh, validation and deferral decisions for scalar, EXISTS, IN and quantified expressions. [Correlation analysis](Subqueries/SubqueryAnalysis.prg) identifies outer references. [Grouped expressions](Aggregates/GroupScope.prg) refresh against their current group and restore its source positions. [Subquery strategies](Subqueries/Strategy.prg) select evaluators. [Per-execution results](Subqueries/Results.prg) publish completed values and own transferred membership lists. A validated scalar memo can answer a repeated key before validation. Only a completed evaluation may populate the memo.

[Eligibility](Subqueries/Eligibility.prg) governs which evaluations may be skipped, shared or moved. Preserve scalar cardinality errors, empty sets, NULL-sensitive membership and the evaluation order of volatile expressions. [Correlation scans](Subqueries/Correlation/CorrelationScan.prg) and specialized probes must respect the enclosing scope. A nested SELECT is a separate query even when it reads the same physical table. [Projection conversions](Results/Projections.prg) apply a scalar's declared scale before it leaves the SELECT. UNION converts each branch before deduplication, then applies the merged field definition. [Subquery output](Metadata/ScalarInference.prg) preserves row-dependent membership precision and variable text length across cursor and in-memory paths.

In FoxPro, [`SqlSubqueryValueCapture`](Subqueries/SubqueryValueCapture.prg) retains computed Numeric and Float values after projection, DISTINCT, ordering and TOP. The temporary cursor tracks cardinality and UNION row positions. A calculated width can be too small to store the result, so consumers read the projected values from `RawValues`. `SubqueryStorageOperand` identifies explicit casts, including those under MIN and MAX. These keep their storage checks in each branch. Ordinary destinations still write through the RDD.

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

- **INSERT.** `InsertValues` binds [columns](Dml/Insert/Columns.prg) before [appending](Dml/Insert/Writer.prg). [Assignment conversion](Values/AssignmentConversion.prg) shares strict checks between single rows and UPDATE. Batch conversion keeps the source type and lets each writer check NULL at the appropriate time. `InsertSelect` resolves the target first, materializes the source, then checks the target identity again before appending. Keep [array, object and memory-variable binding](Dml/Insert/InputBinding.prg) separate from the driver's validation and append operations. [VFP INSERT wrappers](../../XSharp.VFP/SQL/EmbeddedSql.Insert.prg) preserve the prior tally for single-row VALUES, FROM NAME and FROM MEMVAR. Batch forms can report a partial count after failure.
- **UPDATE and DELETE.** `SqlDmlExecution.Execute` resolves the target and [prepares sources](Dml/Planning/SourcePlanning.prg). [`JoinedDmlCandidates` and `MatchDmlSource`](Dml/Planning/CandidatePlanning.prg) separate possible targets from confirmed matches. [UPDATE](Dml/Execution/Update.prg) changes a matched target once. Stable correlated scalar updates collect qualifying records and scalar values before writing so cardinality errors precede all writes. The scalar uses the original target key while ordinary assignments run in sequence. Statements with callbacks or mutable sources retain row-by-row visibility. [DELETE](Dml/Execution/Delete.prg) uses comma-separated sources and defers deletion when other reads must still see the original rows.
- **Failure.** `SqlWriteTarget.WriteRecord` uses driver write rules when available. With the stock FoxPro lock pair on recognized legacy DBFs it releases only record locks acquired for the write. Custom callbacks and other drivers retain their own locking behavior. Keep write and unlock errors observable. Restoring the previous tally after an error does not roll back earlier writes. See [failed SQL writes](../../XSharp.EmbeddedSQL.Tests/README.md#failed-sql-writes-on-dbfvfp) for the applicable guarantees.

### DBFVFP buffering

[IVfpBuffering](../../XSharp.Core/RDD/DbCapabilities.prg) is an optional work-area capability. [DBFVFP](../../XSharp.Rdd/DbfVfp/VfpBuffering.prg) owns the pending record images, memo values, field states, private append identities and locks. FoxPro routes `MULTILOCKS`, `SQLBUFFERING` and `AUTOINCERROR` through the active [data session](../../XSharp.Core/RDD/DataSession.prg). Explicit `USE` applies the session default. The FoxPro command evaluates the order on the opened alias before restoring the caller's selection for `USE ... IN`. SQL opens and cursor attachments keep their own mode. Buffered and immediate appends evaluate defaults in field order against the new row. Buffered `REPLACE` keeps successful assignments if a later clause fails. SQL groups its assignments by row. A clean row buffer retains its conflict snapshot across a no-op submission and commit. Rollback invalidates the snapshot. Submission enters the existing checked edit or append path. Participating writes then use the same staged DBF, FPT and CDX state as unbuffered transactions.

[DBFVFP locks](../../XSharp.Rdd/DbfVfp/VfpTransactions.prg) stay on the original handle. The last open aliases of a shared table in a FoxPro data session retain closed owners until unlock or final close. Command unlocks cover the table, while internal cleanup releases only the locks it acquired. Transaction levels track logical lock ownership separately from physical write protection.

[Record publication](../../XSharp.Rdd/DbfVfp/VfpPublication.prg) coordinates same-session shared FoxPro writers at the common DBFVFP save boundary. An accepted write updates hot siblings' encoded CDX baselines without changing their pending images or locks. Shared memo retirement state retains blocks still referenced by a published or hot record, and transaction cleanup checks the surviving image before releasing a replaced block. Checked edits and ordinary staged memo writes share this policy. Checked submission carries acceptance separately from the boolean result, including a confirmed implicit cascade commit. Rejected edits restore the native record snapshot and nontransactional CDX keys before unlock or positioning. Accepted edits leave the pending set even when cleanup fails. Subsequent submissions retry retained header, memo, lock or transaction cleanup before considering new writes.

[FoxPro imports](../../XSharp.VFP/Database/DbFunctions.prg) prepare the current buffer and check the type of the `FOR` expression on the destination before opening a file. DBF imports use the [transfer map](../../XSharp.Core/RDD/RDDSupport.prg) to check generated keys before scanning and convert matched fields as the driver builds each row. DBFVFP copies the deletion marker into the initial image before checking rules and filtered candidate keys. DBF predicates read the source. The [CSV reader](../../XSharp.Rdd/Other/DELIM.prg) counts supplied columns so missing fields stay blank and unassigned. CSV and array predicates run after assignment on a provisional destination row, even in mode 1. Rejecting that row preserves earlier rows and consumes its generated keys. File imports validate every accepted row, while an array import can leave the last row pending.

At transaction entry, the work area saves its position only if the current row has an unvalidated edit. Each active transaction level retains the prior image of each edit on its first change. Validation alone can change enumeration and index visibility, so it preserves the prior flags and last validated image even when the row data stays unchanged. Completion drops that level's saved entries or restores them on rollback, even when no write reached storage.

Keep the DBF record count limited to submitted records, including staged transaction appends. `NavigationCount` adds provisional rows only for work-area movement. The buffer maps those virtual positions to stable negative identifiers. When a shared table grows, synchronize the virtual slots before enumerating pending records, calculating movement or collecting CDX keys. Replay and rollback follow pending IDs only within the same batch, since submitting every edit lets the next append reuse `-1`. An accepted append leaves the pending set even if lock cleanup subsequently fails. If the driver cannot tell whether a physical append was published, it blocks replay.

[Validation](Expressions/Binding/Validation.prg) evaluates each FoxPro buffering hint once per statement, even for a correlated derived table. [Source binding](Sources/DuplicateSources.prg) snapshots each occurrence independently. The [duplicate reader](Sources/DuplicateReader.prg) copies submitted values into ordinary columns, preserving AUTOINC values. For a buffered view, `IVfpBufferAccess.CopyBufferSnapshot` overlays private edits on the copy using the source code page. The reader owns its field states and record identities. Source locks and transaction frames remain with the original work area.

Physical keys and cached direct reads can miss private edits. Keep those paths disabled for a buffered source unless they can prove equivalent visibility. DML writes through the original work area and leaves buffer locking to DBFVFP. FoxPro resolves a physical write target to the most recently opened matching alias in the data session. Exclude private SQL readers from this lookup. When opening a write target, [PrepareBuffer](Dml/Execution/WriteTarget.prg) submits a row buffer or validates a table buffer before binding expressions or reading sources. The [insert writer](Dml/Insert/Writer.prg) checks each SELECT row and each nonfinal ARRAY row. A rejected append leaves earlier accepted rows intact. [Candidate planning](Dml/Planning/CandidatePlanning.prg) probes submitted keys and includes every pending slot before testing the predicate on the live target. The last visited record determines which row remains pending. Joined writes and subqueries use safe target restrictions independently of optimizer settings. Source matches alone cannot determine the final position. The matcher stops at the initial record count even if another writer adds an indexed row during the probe.

Other DML sources follow the same visibility rules as SELECT sources. For repeated row-buffered sources, check nested reads in the same branch before copying the first occurrence. Already materialized derived tables and separate UNION branches keep their own snapshots.

[File imports](../../XSharp.Core/RDD/Workarea.prg) use the validated append path for buffered destinations. Build the transfer map once and finish each new row before advancing the source. A failure to leave a previous edit must preserve that edit. [Array imports](../../XSharp.VFP/Database/DbFunctions.prg) evaluate the filter on the proposed row before accepting it.

Buffered CDX movement rebuilds the visible key list after an edit. Candidate validation uses the same key encoder and tag condition as navigation. When checking other pending keys, select each row image together with its memo values and restore the caller's image on exit. Ordinary UNIQUE tags start with the actual CDX owners and track pending ownership in validation order. Sort the merged owners by key and record number so partial submission preserves ties. Keep the last ordered key across direct GO operations and use it only for the corresponding tag and record. For a changed key, resume physical records from the old index position and pending records from the edited key. `INDEXSEEK()` probes the last validated version. A moving hit restores the original position before leaving the row and moving to the matched identity. `KEYMATCH()` validates first and bypasses the work-area filter and deletion setting for the probe. When the current row leaves a conditional tag, resume from its insertion point using the tag comparison, record number and direction. Resolve pending relations before selecting a buffer entry, since positioning a child can submit its previous row.

### Result destinations and schema changes

[`SelectDestination`](Results/Destinations.prg) chooses the publication path. Ordinary cursor replacement can close an existing target once replacement starts. A self-replacing query stages its result so it can still read its source. `INTO ARRAY` and `INTO TABLE` use `ExecuteSelectIntoTemporaryCursor`. When the query returns no rows, the caller's array remains unchanged. See [replacement failures](../../XSharp.EmbeddedSQL.Tests/README.md#sql-targets-and-failed-result-replacement).

[`SqlFunctionInference`](Metadata/FunctionInference.prg) uses the caller's aliases, derived tables, subquery results and schema cache. Conditions in IIF and ICASE do not supply result types. SUM and AVG use scalar operand inference for both the output field and the choice of Currency accumulation. Keep the runtime fallback for projections whose metadata cannot be known before reading a value. Test both populated and empty results.

[`SqlSchemaReader`](Sources/SchemaReader.prg) supplies [typed field metadata](Metadata/FieldDefinition.prg) to SELECT, subqueries, DDL and storage. [`SqlCursor.AppendResult`](Storage/Cursors.prg) applies the target field conversions and writes the row. The [legacy `SqlEngine.AppendSelectResult` overload](Results/Schema.prg) adapts array schemas at the compatibility boundary.

```mermaid
sequenceDiagram
    participant C as SQL command
    participant S as Staging
    participant F as SqlTablePublication
    participant D as Work areas and catalog
    C->>S: Stage schema or rows
    C->>F: Install
    F->>F: Prepare, check and install
    C->>D: Open result and update catalog if needed
    alt Success
        C->>F: Commit
    else Failure during publication
        C->>F: Check commit state before rollback
        C->>D: Restore areas when safe
    end
```

[CREATE](Ddl/Create.prg) prepares columns, keys and rules once. [Cursor initialization](Ddl/CreateCursor.prg) owns temporary aliases and restores the previous cursor on failure. [Persistent CREATE](Ddl/CreateTable.prg) and [SELECT INTO TABLE](Storage/SelectTableDestination.prg) share [file and custom table staging](Storage/TableStage.prg). Each command owns its catalog changes. During ALTER, the [copy plan](Ddl/SchemaCopy.prg) maps fields by ordinal, preserves deleted rows and restores AUTOINC counters before flushing.

[SqlTablePublication](Storage/TablePublication.prg) tracks the stage, suspended areas, installation and commit. It uses [SQL table guards](Storage/TableMutation.prg) and Core's [DbTableFileSwap](../../XSharp.Core/RDD/DbTableFileSwap.prg) for recovery. DROP remains separate. Respect the commit state and retain files needed for [pending recovery](../../XSharp.EmbeddedSQL.Tests/README.md#schema-change-recovery).

[SQL key creation](Ddl/Constraints.prg) sets `DbOrderCreateInfo.CatalogManaged` because CREATE and ALTER register their own keys. For standalone FoxPro structural tags, [DBFVFP](../../XSharp.Rdd/DbfVfp/VfpIndexes.prg) uses the [catalog change scope](../../XSharp.Core/RDD/DbcSupport.prg) to lock the owning DBC and recover failed changes. The RDD journals CDX pages and the DBF header for the duration of the command. Deletion of the last tag removes the CDX only after the catalog update succeeds.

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

### Standalone xBase predicates

[`ExpressionParser.TryParse(source, OUT VAR expression)`](../Parser/ExpressionParser.prg) reads one complete expression into a fresh `SqlExpressionContext` tree. It returns false and a null result on invalid syntax. Parsing needs no work area and never expands command macros, resolves names or executes functions. Comments, command continuations, SQL clauses and trailing input are rejected.

The [common grammar](../Parser/ExpressionParser.Grammar.prg) covers names, qualified fields, calls, parentheses, literals, arithmetic, comparisons and logical operators. Both lexers recognize `.T.` and `.Y.` as true and `.F.` and `.N.` as false. Comparisons bind first, followed by NOT (also `!`), AND, XOR and OR. Dotted and bare operators share precedence. Compact forms such as `items->id=1.OR.items->id=2` work. Leave a space before `.XOR.` after a number, as in compiled xBase.

[`SQLParser`](../Parser/Sql/SQLParser.prg) extends the grammar with SQL clauses, subqueries, aggregate calls, casts and predicates such as IN, LIKE and BETWEEN. SQL binding rejects XOR. The [dialect evaluator](Expressions/DialectEvaluator.prg) resolves logical constant abbreviations after field and variable lookup and selects the power operation for AUTOINC.

`XBasePredicateBinder` accepts `FIELD->`, `_FIELD->` and the current alias with `->`. The thread-local `RuntimeState.XBaseOptimizeImplicitFields` option defaults to false. Enabling it also binds bare and current-alias dotted names to fields. A bare name matching the schema cannot supply a captured value or a value from a caller-supplied map in either mode. Stored tag definitions retain field resolution independently of the predicate setting. Escaped and alternate names must resolve to the same physical ordinal. Explicit `m`, `MEMVAR` and `_MEMVAR` references are read once per name per call. Missing values, other areas, nullable fields, untrusted application calls and unsupported conversions prevent binding. Both sides must bind before constant folding. The [binder](../Query/XBasePredicateBinder.prg) never edits the parsed tree or invokes the macro compiler.

[Expression analysis](../Parser/ExpressionAnalysis.prg) and [key binding](Expressions/Binding/IndexBinding.prg) keep literal recognition and key conversion separate from execution. Standalone comparisons support four-byte Integer, Numeric and Date fields. Numeric keys require zero FloatDelta and a nonzero magnitude below 2^53. Fractional literals require a Numeric field with decimals. Dates use the unambiguous `{^yyyy-mm-dd}` form. Binary and hexadecimal literals, including bare `0b` and `0x`, parse but decline optimization.

Logical fields work alone or with equality and inequality. Simple logical tags can retain the original DBF bytes, so the planner reads the true end of the tag and checks the boundary before complementing it. Fixed-width Character equality requires a nonbinary field, a MACHINE tag and a printable ASCII key. Short prefix probes also require ordinal ordering because a linguistic sort can interleave differently cased prefixes. The binder preserves operand direction, `SET EXACT`, dialect padding and strict `==`. SQL retains its own `SET ANSI` rules. Character and Logical range comparisons decline optimization. Standalone equality on UPPER, LOWER, DTOS, LEFT and PADR reuses SQL target and tag matching. Only a complete printable ASCII key with ordinal comparison and a MACHINE tag can narrow candidates. The original expression must recheck the result, so these probes cannot be complemented.

[SqlBitmapAccess.PlanTerms](../Query/Candidates/BitmapAccess.prg) groups compatible ranges and same-field alternatives for SQL and standalone callers. A null bitmap declines the plan. An empty bitmap is a successful lookup. A validated AND can narrow candidates with a subset of its terms. Coverage follows the original conjunction order when folding preserves the slots. OR requires candidates for every branch. NOT, XOR and inequality require exact, two-valued operands. Standalone point sets and independent probes have a bounded budget.

[XBasePredicateOptimizer.Plan](../Query/XBasePredicateOptimizer.prg) requires optimization enabled and a stable, exclusive DBFCDX or DBFVFP area with at least 1,024 records. Transactions, pending edits, filters, relations and scoped or incomplete active orders prevent probing. An active order must use a simple field or pass the same expression and tag checks as a probe. Results cover physical records, including deleted rows. The caller must enforce visibility and recheck the original block on candidates. Propagate storage errors.

### DbEval traversal

[Workarea.DbEval](../../XSharp.Core/RDD/Workarea.prg) owns positioning, scope, callbacks and tally. [DbEvalPlan](../../XSharp.Core/RDD/DbEvalPlan.prg) resolves the optional XSharp.Data provider once. The provider parses one parameterless block from compiler-generated or built-in macro source. FOR and filter blocks share the implicit field policy. A policy change during a callback resumes ordinary traversal. Explicit memory variables and directly captured typed locals are checked again after callbacks. A leading conjunction can narrow the scan up to its first unsupported term. The original FOR block runs on the first visit and on each candidate.

Only an exclusive area or a caller-held file lock protects the scan. The planner suspends a trusted, field-only filter and child synchronization during index probes, then restores them before returning. It binds the actual filter block independently of its description. Incoming relations prevent planning. Outgoing relations, NEXT and WHILE retain normal single-step navigation. WHILE runs first on every visit. RECORD bypasses planning.

ALL and REST may jump between physical candidates, checking deleted status and the filter on landing. Sparse simple and verified expression orders use the CDX key encoder and comparison with record-number ties. Trusted application functions retain single-step navigation with membership checks to avoid speculative key evaluation. Including the starting record preserves REST within duplicate keys. A write drops the saved order and retains membership checks. Successfully written rows become candidates in every active evaluation on the area, including new records. Normal navigation owns pending writes. Structural changes, unexplained stream changes, lost protection or changed bindings resume ordinary traversal without replaying callbacks. [Shared tests](../../TestSupport/XBasePredicateTests.prg) cover these contracts across dialects.

### Index access contracts

[Join candidate planning](Joins/Planning/CandidatePlanning.prg) checks which inputs can be restricted and when one input can probe another. SELECT keeps [independent OR planning](Select/Access/JoinCandidates.prg) and predicate coverage. DML decides when physical probes are safe and retains responsibility for target positioning and first-match updates.

`SqlCandidateBitmaps` drops unrestricted bitmaps after OR composition. A missing bitmap leaves the input unrestricted. An empty bitmap rules out every record. Keep the SELECT candidate cache even when its map is empty because independent OR arms may still restrict pairs. Materialize lists lazily. `SqlCandidateRecords.Collect` reads the whole input when passed a missing bitmap, so callers that can defer traversal should keep their list unset. SELECT follows the active order and DML requests physical order. Both respect the visibility settings in effect during collection.

Choose and bind the lookup during planning. The lookup reads the current outer key or DML target, while the row source interprets identifiers and positions the inputs. The operator owns residual checks, unmatched rows, first-match rules and write sequencing.

- Implement `ISqlCandidateLookup.TryFindMatches` for a new access path. Return true with a borrowed list in input order, including duplicates. An empty list proves a miss. Return false to request the original scan, and propagate read errors. Consume the list before probing that lookup again.
- Use `SqlCandidates` for record lists and tuple scans. An implicit record range starts at one, and tuple positions start at zero. A lookup that can decline without an external record list must implement `ISqlCandidateSource` over the same filtered input. Bitmap and RDD scans can call `SqlCandidates.Probe` and retain their existing traversal on fallback.
- Bind `ISqlCountLookup` only for complete predicates. [Key probes](Access/Physical/KeyProbe.prg) share sparse limits and CDX normalization across joins and correlation. Use `ISqlMembership` for three-valued membership and `ISqlKeySource` for enumeration and intersection across resident and spilled partitions. Only intersect an exclusively owned index after checking key compatibility.
- [Ordered preparation](Select/Access/OrderedAccess.prg) can return an [ordered row source](Select/Execution/OrderedRows.prg) with `ISqlOrderedAccess` for key reads, projection values and source sequence. The [result collector](Results/OrderedResults.prg) buffers ties, restores source order within each group and flushes the last group. A temporary TOP prefix uses an ordinary scan and retains final sorting. [Ordered execution](Select/Execution/OrderedTrial.prg) installs a trial source temporarily and restores the original on abandonment. Only accepted rows advance the TOP cutoff. Every visited key counts toward the trial budget.
- The consumer disposes its bound lookup when it implements `IDisposable`. Adaptive lookup retains the physical strategy until a replacement succeeds. Sorted lookups borrow immutable indexes from the correlation scope. Keep mutable bounds, result buffers and RDD positioning outside shared storage.

### Coverage and fallback

`SqlAccessSelection` captures eligibility at the start of each SELECT access attempt. Candidate preparation preserves strategy priority. Row-source binding decides how to traverse the candidates. Finalization keeps exact coverage, residual evaluation and the fallback reason together. An ordered retry uses a fresh selection.

- **Eligibility.** [Expression safety](Expressions/Analysis/ExpressionSafety.prg) and `SqlSourceStability` protect evaluation order and data visibility. `SqlKeySemantics.SupportsOrderedKey` recognizes Date, four-byte Integer and Number with zero `FloatDelta`. Each strategy still checks its own field, comparison, tag and visibility requirements. A physical `M` alias can resolve to memory variables, which rules out shortcuts based on field values. `LIKE` prefix seeks require `RuntimeState.CollationMode` to be `Ordinal` because a linguistic index can separate matching prefixes. Active filters, relations, orders, sharing, transaction overlays, volatile output and per-row subqueries can invalidate an otherwise useful index.
- **Access.** `SqlIndexHelper` matches compatible keys. [Coverage checks](../Query/Indexes/SqlIndexHelper.Coverage.prg) and [key traversal](../Query/Indexes/Traversal/) operate on the selected order. `SqlBitmapAccess` can choose point reads, bounded ranges or broader traversal. Intersect safe restrictions for `AND`. For `OR`, account for every branch before excluding a record. Only negate a set when the handling of unknown values is proven correct.
- **Ownership.** [SqlTemporaryResource](Temporary/Storage/TemporaryResource.prg) holds one operator's reservation and files. Reserve before retaining data. Dispose the owner when its last consumer finishes or an optional build is abandoned. Release group keys separately from the rows used during projection. A successful sorted build transfers its reservation to the correlation cache. The statement closes outstanding files and reports deferred close failures alongside the original error.
- **Extending temporary storage.** Keep SQL expressions, RDD positioning and cost decisions in the caller. Supply typed row encoders and decoders, comparison rules and evaluated keys. Use [hash capabilities](Temporary/Hash/HashIndex.prg) to request enumeration or intersection. A probe borrows its ordered matches until the next probe on that index. [Sorted slots](Temporary/Ordering/SortedIndex.prg) are one-based. Buffer ordinals start at zero. A zero ordinal is a valid match.
- **Failure boundaries.** Recover from private scratch I/O only while the affected operation can abandon its build safely. A read from another index does not change this decision. Preserve complete state until migration succeeds. Let source, expression and active storage failures reach the statement boundary. Never replay effects to recover from a failed lookup.
- **Temporary indexes.** [SqlTemporaryIndexStore](Access/Temporary/TemporaryIndexStore.prg) belongs to the execution's correlation scope. It acquires [sorted indexes](Access/Temporary/TemporaryIndex.prg) over physical records, filtered lists or materialized tuples. It retains sorted row permutations and SQL key values within the statement memory budget (16 MiB by default). [SqlTemporaryStorage](Temporary/Storage/TemporaryStorage.prg) shares that budget across nested operators and isolates reentrant statements. Reuse requires the same source, input record list, row count and compatible key prefix. [Binding](Access/Temporary/TemporaryBinding.prg) gives each consumer independent bounds. [Lookups](Access/Temporary/TemporaryLookup.prg) narrow equality prefixes and range endpoints, then return candidates in original input order. Existing hash and physical join paths get first choice. Always recheck the complete predicate. See [runtime settings](../../XSharp.EmbeddedSQL.Tests/README.md#temporary-sql-indexes).
- **Hash storage.** [SqlHashIndex](Temporary/Hash/HashIndex.prg) maps SQL keys to ordered row ordinals, counts or set entries. SQL owns each index for one execution. The disk flag enables partitioning independently of sorted indexes. Start with a single dictionary and redistribute existing buckets on the first failed reservation. Hashes fold high bits into the low bits before routing both inserts and lookups. A spilled partition can use released memory for its root directory. Sparse intersections retain matching buckets and their original storage. [SqlDiskHash](Temporary/Hash/DiskHash.prg) splits long collision chains and checks decoded keys with the original comparer. Duplicate chains keep the first row inline and append in source order. Stable joined UPDATE and DELETE plans can retain just the first source record when compatible hash keys cover the complete predicate. Key enumeration walks the directory and key chains without reading duplicate rows.
- **Hash payloads.** [SqlHashMap](Temporary/Hash/HashMap.prg) and [SqlStoredRows](Temporary/Buffers/StoredRows.prg) separate key lookups from stable row positions. Call Save after editing a bucket or [aggregate state](Aggregates/StoredGroups.prg) in place. Take consumes a row and drops its resident reference. Ordered output merges directory entries so payloads stay in place. Each merge retains the two current rows. Opaque records first encountered after migration remain in memory by file offset.
- **Compact buffers.** Grouped integer DISTINCT stores pairs of group and value until memory pressure or a type change requires full SQL keys. Group rows and ordered projections estimate their retained size before serialization. [Scalar DISTINCT](Temporary/Hash/HashSet.prg) keeps a budgeted integer set until a different value type or memory pressure requires the general set. [Deferred DELETE](Dml/Execution/DeleteBuffer.prg) keeps record numbers in a list and switches to a bitmap for dense matches. If the list cannot grow within the budget, SQL transfers the pending records to spillable storage before replaying any deletes.
- **Disk-backed indexes.** Both temporary sorted indexes and disk spilling are enabled by default. The [external sorter](Temporary/Ordering/ExternalSorter.prg) drains bounded, stably sorted runs using the [typed record codec](Temporary/Storage/TemporaryRecordCodec.prg). Consumers can read the final merge sequentially. The [disk index](Temporary/Ordering/DiskSortedIndex.prg) materializes it with a sparse offset directory, one decoded block and, when space permits, leading-key separators and an array of input slots. Each consumer collects small spans in a list and broad spans in a budgeted slot bitmap that can spill. Translate slots into source records or tuple positions in input order. SQL owns scratch files through statement cleanup. Do not retain streams or temporary indexes on parsed nodes.
- **Correlated probes.** A stable parent can share a temporary index across [in-memory subquery scans](Subqueries/InMemoryScan.prg) and cursor-based SELECT branches. Bind the outer bounds per consumer and probe on each refresh. Keep membership, scalar cardinality, aggregate and UNION handling in their existing consumers. Duplicate snapshots and DML owners are excluded.
- **Temporary filters and ordering.** [SqlTemporaryFilter](Access/Temporary/TemporaryFilter.prg) unions repeated literal probes on one key into a candidate bitmap. Incomplete ORs cannot restrict a scan. Aggregates, grouping and DISTINCT consume the same rechecked rows. For small ordered TOP results with safe projections and known eligibility, [SqlTemporaryOrder](Select/Access/TemporaryOrder.prg) selects the leading slots and all ties before projecting. The result plan still owns final sorting and tie handling.
- **DML prefiltering.** [Joined candidates](Dml/Planning/CandidatePlanning.prg) may index independent stable source rows before UPDATE or DELETE begins. The lookup preserves first-match order. For a single target, [DML predicates](Dml/Planning/Predicates.prg) finish probing before writes and retain the last physical row for positioning. INSERT SELECT uses the SELECT plan before appending.
- **Whole expression keys.** [ExpressionIndexKey](../Query/Analysis/ExpressionIndexKey.prg) resolves physical fields through each caller's binding rules, checks numeric intermediate bounds and derives fixed character widths. SQL and standalone callers share `MatchExpressionOrder` and `ProbeRange`. [SqlIndexExpression](../Query/Indexes/IndexExpression.prg) preserves token boundaries and literal case for tag matching and range grouping. Verified keys are enabled by default. Application functions and opaque SQL keys require [explicit trust](../../XSharp.EmbeddedSQL.Tests/README.md#complex-expression-indexes), including opaque temporary join keys. Expression probes only narrow candidates. Retain the original predicate and volatility checks.
- **Coverage.** `QueryOptimizationPlan.CandidateBitmaps` holds prefilters for table combinations. Keep the full predicate unless a separate proof permits removing terms. For SELECT, `SqlSelectBitmapResult` distinguishes candidates, partial coverage, exact matches and direct counts. `SqlSelectAccessPlan.RequiresWhereEvaluation` tells the execution loop whether a check remains. For instance, `SqlSelectOrRows` checks the residual branch for rows outside the set of proven matches.

  [`SqlIndexBinding`](Expressions/Binding/IndexBinding.prg) connects a syntax node to the compiled operand used for a seek. Early join probes can work from checked literals alone. A mismatched compiled node must decline the probe. Prepared IN values belong to the current execution and require a stable subquery result.

  [`SqlPredicateCoverage`](../Query/Analysis/QueryOptimizer.Logical.prg) preserves the identity and order of the original conjuncts. [`SqlSelectIndexSlot`](../Query/Analysis/SelectIndexTerms.prg) pairs each source term with its probe, including multiple bounds served by one probe. Before removing exact terms, [`SqlResidualPredicate.TryReduce`](Select/Access/Coverage.prg) checks the source nodes against the compiled AND tree and the coverage sequence. A mismatch keeps the complete predicate. A safe prefix leaves any unproven tail in place. Reduction rebuilds only changed AND nodes. Each access plan carries its own residual and leaves the bound WHERE tree intact.
- **Join and aggregate shortcuts.** [Join order](Joins/Planning/JoinOrder.prg), [SqlHashLookup](Access/Hash/HashLookup.prg) and [SqlIndexLookup](Access/Physical/IndexLookup.prg) affect which pairs are visited. Preserve ON evaluation, unmatched rows and duplicate matches. Direct counts, extrema and correlated reuse each require their own eligibility checks. The direct reader reports the field of an abandoned endpoint trial. Only the in-memory subquery plan owns the aliases and evaluator needed for its retry.
- **Retry.** An ordered probe can avoid sorting or stop early for `TOP`. If `TryAdaptiveTop` abandons a trial, it discards provisional results and leaves the original access plan intact. `RunOrderedTrial` can rebuild the access plan without repeating the trial. See [`TopAndTies`](../../XSharp.EmbeddedSQL.Tests/OrderedAccessTests.prg).
- **Read errors.** An empty span, an unavailable optimization and a failed read have different outcomes. Return no matches for a proven empty span, fall back when coverage is uncertain and propagate an actual read failure. Use [`SqlErrors.IsFatalOrStorageException`](Runtime/Errors.prg) when distinguishing a recoverable optimization failure from a storage or fatal error.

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

[`SqlOptimizationDiagnostics`](Diagnostics/OptimizationDiagnostics.prg) records engine choices and [`QueryOptimizerDiagnostics`](Diagnostics/QueryOptimizerDiagnostics.prg) records optimizer work. `EmbeddedSqlRuntimeOptions` reads the AppContext switches `XSharp.VFP.EmbeddedSql.DisableOptimizations` and `XSharp.VFP.EmbeddedSql.DisableOutOfScopeJoinWorkAreaCompatibility`. The second switch affects compatibility behavior. Keep it independent of optimization comparisons.

## Where to make a change

Start at the narrowest owner. Trace existing callers before introducing a helper. The last column identifies regression cases to add alongside the intended behavior.

| Change | Start here | Also check |
| --- | --- | --- |
| New syntax | `Parser/Sql` and its syntax contexts | Keyword used as an identifier, malformed input, existing host command translation |
| Scalar function | Function metadata, expression compilation and [result inference](Metadata/FunctionInference.prg) | Arity, NULLs, type and width, volatile arguments, availability without VFP |
| Indexed predicate | `Query/Analysis`, `Query/Indexes` and `Query/Candidates`, then `Select/Access` | Partial coverage, missing tags, duplicate keys, visibility and disabled optimization |
| Shared lookup | [Candidate contracts](Access/Candidates.prg), [physical](Access/Physical/), [hash](Access/Hash/) or [temporary](Access/Temporary/) lookup | Empty matches, duplicate order, record numbers versus tuple positions, declined probes and read failures |
| Temporary storage | [Budget and files](Temporary/Storage/), [buffers](Temporary/Buffers/), [hashing](Temporary/Hash/) or [sorting](Temporary/Ordering/) | Memory limits, spill failures, nested ownership, stable ordering and cleanup |
| Ordered SELECT | [Eligibility](Select/Access/OrderedAccess.prg), [trial](Select/Execution/OrderedTrial.prg), [index walk](Select/Execution/OrderedRows.prg) and [ties](Results/OrderedResults.prg) | Reverse walks, NULLs, cutoff ties, rejected rows, abandoned trials and restored focus |
| Diagnostics | [Engine counters](Diagnostics/OptimizationDiagnostics.prg) and [optimizer counters](Diagnostics/QueryOptimizerDiagnostics.prg) | Deltas for success, fallback and disabled optimization, including retries |
| Join strategy | [Planning](Joins/Planning/), [streaming eligibility](Joins/Planning/StreamingEligibility.prg) and [row sources](Joins/Execution/) | Empty inputs, null extension, duplicate matches, callback order and failures |
| Aggregate | [Aggregate planning](Aggregates/AggregatePlanning.prg), group state and result schema | Empty groups, NULLs, overflow, HAVING and direct-path parity |
| Correlated subquery | `Subqueries/Correlation` and result preparation | Repeated keys, NULLs, cardinality errors, outer position and invalidated reuse |
| New destination | `Results` for routing and schema, `Storage` for physical publication | Existing targets, source collisions, empty results and failures during replacement |
| INSERT | [Append path](Dml/Insert/Insert.prg) and [input forms](Dml/Insert/InputBinding.prg) | Host-evaluated values, inserting from the target itself, NULL rejection, partial batches and tally |
| UPDATE or DELETE | `Dml` source planning, predicates and write target | Multiple matches, partial failure, caller locks, record position and tally |
| Dialect rule | Host wrapper and `SqlCommandPolicy` | Nested calls, open aliases, array callbacks and driver selection |
| Schema or file change | `Ddl` validation and `Storage` mutation | Companion files, catalog entries, lock conflicts and recovery after interruption |

### Keep responsibilities local

- Extend a partial class in the file that owns the operation when the method coordinates existing state. Introduce a dedicated type when it owns a resource, an invariant or an independently reusable algorithm. Split files when their responsibilities change for different reasons.
- Share the common operation where callers agree on semantics. For example, CREATE and SELECT INTO TABLE share installation while retaining distinct staging rules. Keep unrelated helpers out of `SqlEngine` and avoid a new abstraction for each query shape.
- Match `XTokenType` instead of comparing token text. Use the parser's promotion mechanism for context-sensitive words. Follow `TryPromoteIdentifier` where a keyword can be a name. Keep binding, execution and index selection out of grammar code.
- Reuse [expression traversal](Expressions/Analysis/Traversal.prg), [validation](Expressions/Binding/Validation.prg) and comparison rules. A pure function may still need the host macro compiler, and its arguments can be volatile. Preserve three-valued logic, short-circuiting, numeric conversions, string padding and collation.
- Use `OUT VAR`, typed locals, typed arrays for fixed sizes and `List<T>` for variable sizes. Reserve `USUAL` and X# `ARRAY` for values or interfaces that require them. Move stable work outside row loops. Measure before adding caches, pooled buffers or specialized paths.
- Prefer existing work-area scopes and checked RDD operations to alias expressions. Use `USING VAR` or `TRY ... FINALLY` to restore temporary state. Respect the driver's error contract. In DBF driver code, follow the existing [`_dbfError()` path](../../XSharp.Rdd/Dbf/RddExtensions.prg). Preserve the reported error at the SQL boundary.
- Keep shared behavior compatible with other dialects and drivers. Record deliberate VFP differences in the compatibility notes. Update this guide when ownership or an execution path changes.

## Validation and review

Run `XSharp.EmbeddedSQL.Tests` in **Release only** on `net47` and `net8.0`. The Debug build makes the indexed read-failure cases take hours. Start each step with focused tests for the changed component. Run the full Release suite at integration points and before completing a cross-cutting change.

| Evidence | How to obtain it |
| --- | --- |
| SQL behavior | Extend [XSharp.EmbeddedSQL.Tests](../../XSharp.EmbeddedSQL.Tests/) with positive, boundary and negative cases. [Parity tests](../../XSharp.EmbeddedSQL.Tests/SqlParityTests.prg) replay checked-in VFP results. [Differential tests](../../XSharp.EmbeddedSQL.Tests/DifferentialTests.prg) compare seeded queries. |
| Optimizer behavior | Run both enabled and disabled cases. Assert results, errors and side effects before checking strategy and fallback counters. Include reordered or incomplete coverage and a forced fallback where relevant. See [optimizer contracts](../../XSharp.EmbeddedSQL.Tests/OptimizerContractTests.prg). |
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

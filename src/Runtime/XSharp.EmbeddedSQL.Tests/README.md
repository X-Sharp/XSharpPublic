# Embedded SQL compatibility notes

For engine internals, source layout and contributor guidance, see the [embedded SQL architecture guide](../XSharp.Data/EmbeddedSql/Architecture.md).

For VO, Vulcan, XBaseNet, XBase++ and Harbour, see [shared SQL commands and work-area requirements](../XSharp.EmbeddedSql.DialectTests/README.md).

## Verifying SQL compatibility

The FoxPro test projects, transaction worker and benchmark use `/dialect:FoxPro /vo10+ /vo11- /vo12+ /vo13+ /vo14+` via `TestSupport/FoxCompatibility.props`. These options cover mixed conditional branches, truncating conversions, fractional division, string comparison and FLOAT literals in compiled code. The VFP tests also enable `/fox2+` to exercise parenthesized array access. The SQL tests use `/fox2-`. Compare direct calls, macros and SQL separately. Macros have their own compiler options and SQL also applies result column conversions.

The tests replay checked-in reference data without requiring a Visual FoxPro installation.

The normal test run replays all 187 cases in `Vfp9.tsv` with and without optimization. The fixture records VFP 9.0.7423 results with engine behavior 90, code page 1252, SET DECIMALS TO 2 and EXACT OFF. Each case records its ANSI or GENERAL setting, SQL and either an error or the row count, column metadata and values. Character bytes include padding.

The 78 UPDATE and DELETE cases in `Vfp9Dml.tsv` check affected rows, `_TALLY`, the selected alias and record positions.

By default the suite also compares ten deterministic seeds each for reads and writes, mutates 250 SQL commands and runs 100 resource checks. Set `$env:XSHARP_SQL_STRESS = '1'` before running the same tests for 200 read seeds, 100 write seeds, 10,000 parser mutations and 10,000 resource iterations. The parser and resource tests run in separate worker processes.

## Field names in compiled FoxPro expressions

With `/fox3+ /undeclared+`, a bare read such as `qty` checks the current work area before a `LOCAL` or routine parameter. A matching field wins even when its value is NULL. Use `m.qty` for direct access to the variable. In a codeblock, the selected area at evaluation time determines the field. `VAR` locals and codeblock parameters keep their lexical binding.

Under both switches, `qty = qty + 1` reads a matching field and assigns the result to the local, parameter or memory variable. The same applies to `:=` and `STORE`. Code that previously updated a field through an undeclared name should use `REPLACE qty WITH ...` or `items->qty := ...`. X# retains its existing dotted assignment behavior. When `items` is an open alias, `items.qty := ...` can still update the field, unlike Visual FoxPro object assignment.

X# keeps variable targets for compound assignments, increments and by-reference arguments. Visual FoxPro raises error 11 for `@qty` when a field shadows the variable. Use `@m.qty` for portable by-reference calls.

X# keeps the declared type of a typed local or parameter for overload selection and converts a matching field to that type. Use an untyped `LOCAL` or `USUAL` to preserve the field's value type as in Visual FoxPro. With `/fox3+` alone, `items.qty` already prefers an open alias over a `LOCAL` object. Use `items:qty` to force member access. A known member of a `VAR` local stays early bound.

These switches apply to compiled expressions, including host values supplied to INSERT. SQL text, macro compilation and the [standalone optimizer setting](#dbeval-and-for-conditions) have separate name resolution rules. Rebuild callers with a matching XSharp.RT that provides `__TryGetField`.

## FoxPro string results and NULL

Compiled calls to `STR()`, `PADL()`, `PADR()` and `PADC()` return `STRING`, including calls with a `USUAL` value. These calls preserve the earlier XSharp conversions. For example, `STR(.NULL.)` formats zero, `STR(1,,2)` uses the default width of ten, and an empty padding fill uses a space. Invalid numeric dimensions still raise errors.

For strict VFP argument checks and FoxPro NULL propagation in compiled code, call `StrNullable()`, `PadLNullable()`, `PadRNullable()` or `PadCNullable()`. These return `USUAL`.

The runtime macro compiler binds unqualified calls to these four built-ins to their nullable versions by default in FoxPro. To use the ordinary string functions in newly compiled macros, set `FoxNullableFunctions` to `FALSE` on the active compiler after selecting the dialect.

```xsharp
VAR compiler := (XSharp.Runtime.MacroCompiler)RuntimeState.MacroCompiler
compiler:Options:FoxNullableFunctions := FALSE
```

Previously compiled codeblocks keep their binding. Qualified calls such as `XSharp.VFP.Functions.Str()` always select the named implementation. FoxPro SQL uses the nullable functions in either mode. This applies to expressions evaluated by SQL. Values already evaluated by the host retain their original semantics.

Applications built against the temporary `USUAL`-returning signatures must be recompiled when moving to the restored `STRING` signatures. Use the nullable functions explicitly where those applications relied on direct NULL propagation.

## Expression NULL tests

X# evaluates `IS NULL`, `IS NOT NULL` and `ISNULL()` on each row. This also applies to expressions such as `amount + 1 IS NULL`, `ISNULL(amount > 1)` and `ISNULL(txt + 'a')`.

VFP 9 can reuse an expression's initial NULL status. SELECT can depend on physical record one even after repositioning. UPDATE and DELETE can depend on the starting record. With the values 1.25, -1.50, 0 and NULL, X# updates only the fourth row for `WHERE amount + 1 IS NULL`. VFP can update no rows when starting on the first record. For `DELETE ... WHERE amount + 1 IS NOT NULL`, X# deletes the first three rows and VFP can delete none when starting on the last record. This also affects `_TALLY`. Test the field directly with `amount IS NULL` when that expresses the intended condition.

## Additional SELECT syntax

X# accepts the following forms that VFP 9 rejects.

- The select list can contain predicates such as `id IN (1,2)`, `txt LIKE 'a%'` and `amount BETWEEN 1 AND 2` (VFP error 36).
- Grouped queries can use `ORDER BY COUNT(*)` or `ORDER BY grp + 0` (errors 1300 and 1808). Use an output alias or ordinal for portability.
- HAVING accepts IN and EXISTS subqueries (error 1810) and a logical aggregate such as `HAVING MIN(flag)` (error 1803).

## Character widths and Varchar spaces

In the FoxPro dialect, a width such as `LEFT(txt, n)` can come from the first physical record even when WHERE excludes it. Later rows can be truncated before DISTINCT or ORDER BY. Use an explicit width for predictable output.

FoxPro SQL sizes computed text before applying the output column limits. An empty operand contributes zero characters. The final Character or Varchar column has a width of 1 through 254. A 255-character result is truncated to the column width. A longer result raises error 1903 when read. Older X# versions could promote long concatenations to Memo automatically. Use `CAST(expression AS M)` to retain the complete value. Direct Memo fields retain their type.

When UNION widens Character to Varchar, SQL keeps existing blanks. Ordering and duplicate removal treat trailing spaces as padding. DBFVFP uses the stored Varchar length on read, preserving explicit trailing spaces in tables, cursors and materialized query results.

## DBFVFP binary data

Blob (W) and binary Memo (M NOCPTRANS) fields store payloads in the FPT. Normal field access uses bytes. Code that passes complete FPT blocks to binary Memo fields must set `ReturnRawData` for those writes. In that mode, reads also include the eight-byte header.

Older X# builds could create W fields without an FPT or write input bytes directly into the pointer. Back up the DBF and its companions. For affected tables, export the other fields with the original build, recreate the table and reload the binary data from its original source. A pointer alone cannot recover a missing payload.

## Logical constants

Embedded SQL accepts the X# logical constants `TRUE` and `FALSE` in all supported dialects. FoxPro, VO and Harbour also accept `FALS`. These names are case-insensitive. A matching field or variable takes precedence. Use `.T.` and `.F.` for unambiguous constants and for compatibility with Visual FoxPro 9.

## Shared scalar functions

Embedded SQL evaluates `ISNULL`, `INLIST`, `BETWEEN`, `ROUND`, `DTOT`, `TTOD`, `NVL`, `EVL`, `IIF`, `ICASE`, `ISBLANK` and `VARTYPE` in every supported dialect. These calls take precedence over host functions of the same name. The arguments of INSERT VALUES still compile in the caller's dialect.

- `NVL` and `EVL` evaluate both arguments. `NVL` substitutes for NULL. `EVL` substitutes for an empty value and preserves NULL. `IIF` and `ICASE` evaluate only the chosen result. `VARTYPE(expr, .T.)` reports a known declared type for a NULL value.
- VFP 9 can size character results from the branch selected on the first physical record, even when a filter excludes it. This can truncate later values. Use an explicit `CAST` for a fixed width. X# retains the wider inferred definition when sampling would require reading multiple sources or repositioning an unsafe source.
- In the FoxPro dialect, a projected `IIF`, `ICASE`, `NVL` or `EVL` can raise error 9 when a later value conflicts with the selected column type. Correlated scalar subqueries sample blank inner fields. A separate UNION arm with no outer references uses its own first record. If there is no common type and safe sampling is unavailable, the first non-NULL result sets the type. Explicit casts, function arguments, aggregate inputs and membership comparisons consume the selected value directly.
- X# keeps sufficient numeric width and scale for both branches. VFP 9 can choose `N(1,0)` for `NVL(price, 0)` when the first price is NULL and display asterisks for later prices. X# also keeps an inferred type for `IIF` and `ICASE` when the selected branch is an untyped NULL. VFP 9 can report error 1890.
- SQL `IN` and `NOT IN` stop evaluating list expressions at the first match. A NULL item leaves later matches reachable. `INLIST` evaluates every argument.
- X# keeps the host `=` comparison for `INLIST` and accepts more than 25 list items. VFP 9 SQL uses SET ANSI for string membership regardless of SET EXACT and rejects a 26th list item with error 1230. Use the SQL `IN` operator for SQL string comparisons in X#.
- X# infers nullable DateTime, Date and Numeric columns for `DTOT(.NULL.)`, `TTOD(.NULL.)` and `ROUND(.NULL., 0)`, respectively, even for empty results. VFP 9 can reject projections of untyped NULL with error 1890. A NULL in a typed field propagates through these functions.

X# also accepts SQL predicates such as `label LIKE '50%'` and `id IN (1, 2)` in UPDATE assignments. VFP 9 rejects these infix forms in SET. String comparisons in assignments follow SET ANSI.

In FoxPro, preparing SELECT columns can call user functions before the scan, even for empty results. Column type and nullability can require separate evaluations. Explicit CAST nullability prevents recursive nullability inspection. This also applies to subquery results. Avoid relying on exact callback counts. X# skips redundant inspections and can defer inference for expressions that depend on caller variables, multiple sources or unsupported work areas.

VFP 9 can call a user function twice on the starting record while preparing an `UPDATE` or `DELETE`, even in a branch the scan skips. X# checks built-in predicates on the starting record when safe. It skips this extra check for predicates containing user functions, object properties or subqueries to avoid repeating side effects. An error in such a predicate can surface during the scan after earlier rows have changed.

## Known runtime differences

The following functions use XSharp.VFP. The differences also occur outside embedded SQL.

- `CHRTRAN('aba','ab','ba')` returns `aaa` in X# and `bab` in VFP 9. The runtime applies successive replacements, so a replacement can itself be translated or deleted.
- `BINTOC(1,'B')` and `BINTOC(1,'F')` have the expected lengths but different byte representations. X# accepts some invalid flags, including `'Z'`, for which VFP reports error 11.
- One-argument `TRANSFORM(.NULL.)` returns the four characters `NULL` in X# and the six characters `.NULL.` in VFP. This affects lengths, comparisons and projected text.

## Numeric and Float comparisons

DBFVFP can read a stored Numeric or Float value one floating-point step above or below the corresponding SQL literal. This also affects ordinary two-decimal fields. With zero FloatDelta, an `N(12,2)` value of `1.14` can fail `n = 1.14` and satisfy `n > 1.14`. An `F(12,2)` value of `1.36` can satisfy `f < 1.36`. VFP 9 excludes both boundary values from those strict inequalities.

This can change which rows UPDATE or DELETE modifies. It also affects ranges and IN lists. The discrepancy was reproduced with and without indexes and SQL optimizations. Changing the projected scale does not correct a predicate evaluated on the original field value.

## Numeric projections and overflow

Currency literals such as `$12.50`, `-$1.25` and `$-1.25` project as `Y(8,4)`. X# rounds halfway values away from zero at four decimal places and reports error 1988 if the rounded magnitude exceeds `922337203685477.5807`. Between character expressions, `$` still tests for a substring.

Use explicit aliases after Currency literals. VFP 9 reads `SELECT $1e2` as `SELECT $1 AS e2` and `$0x12` as `$0 AS x12`. X# rejects the joined forms with error 36. Both engines accept the explicit aliases.

Integer casts and direct integer AVG projections truncate toward zero. For an Integer column `id` containing 1 and 2, `AVG(id)` projects 1 and `AVG(id) + 0.0` yields 1.5. Negation and function calls produce numeric operands, so `AVG(-id)` yields -1.5 and `AVG(ABS(id))` yields 1.5. Numeric totals use floating-point accumulation, including VFP's observed cancellation of small values between large opposite operands. Currency totals, including Currency-valued arithmetic, use decimal accumulation and round midpoint averages away from zero at scale four. SUM on Numeric and Float fields retains the source scale. In FoxPro, AVG on Numeric, Float and Double uses the greater of the source scale and SET DECIMALS. Double columns accept `B(0)` through `B(18)`. Bare `B` uses SET DECIMALS. Newly created DBFVFP columns preserve Double precision metadata and report four decimal places for Currency. Existing files need no conversion.

Numeric and Float casts keep the full value in arithmetic and comparisons. A projected value takes the declared scale, including inside a scalar subquery. Membership compares row-dependent numeric expressions at full precision. Constant casts and aggregate results use their projected scale. A Double's decimal setting affects its presentation. Bare Character and Varchar casts use width one.

In FoxPro, a constant quotient can have a different projected scale when a larger expression consumes it. With SET DECIMALS TO 2 and an Integer field `id` equal to 1, `SELECT 1/3` projects 0 while `SELECT id+1/3` projects 1.33. The same distinction applies to powers and numeric function arguments.

A numeric calculation can exceed its inferred width. A FoxPro scalar or membership subquery can still use the projected number, including when optimizations are disabled. For example, `0 < (SELECT 2^40 FROM samples WHERE id=1)` is true. VFP 9 can expose overflow markers, so equality comparisons involving these values can differ. Explicit narrowing casts and physical cursor and table writes still enforce storage limits.

FoxPro `ABS(-2147483648)` returns 2147483648. X# widens the result for an Integer argument with the same value as well. In VFP 9, `ABS(id-1)` with Integer `id = -2147483647` can stay negative and overflow the projected field.

VFP can return an overflow marker in a cursor cell. X# raises `OverflowException` for `CAST(2147483648 AS I)` and `DivideByZeroException` for `1/0`. The replay checks these exceptions explicitly. In the FoxPro dialect a power outside the finite Double range raises numeric overflow (39). A negative base with a fractional exponent or zero raised to a negative exponent raises the VFP power domain error (78).

## SQL targets and failed result replacement

SQL uses open aliases first. Closed free tables use the default RDD at statement entry. Choose the driver that matches the table's memo and index formats, or open the table explicitly. Database members and FoxPro SQL output continue to use DBFVFP. See [RDD capabilities](../XSharp.Data/EmbeddedSql/Architecture.md#rdd-capabilities) for driver registration and index eligibility, and [shared commands](../XSharp.EmbeddedSql.DialectTests/README.md) for the other dialects.

Explicit file paths identify physical files. If another DBF already uses the requested alias, SQL opens the requested DBF under an unused alias. Use ALIAS() to obtain the selected result name. VFP 9 can open two databases with the same filename in different directories. X# rejects the second explicit path if the database manager cannot open it independently. Close the conflicting database first.

For SELECT INTO CURSOR, a source or column validation failure before replacement leaves an existing cursor intact. Grouped SELECT checks projections, HAVING and ORDER BY before replacing the target. UNION checks its final ORDER BY after replacement starts, so an invalid result ordinal closes the target. Once replacement starts, a failure closes the target, including when it was also a source. This matches VFP 9. Use a separate result alias if the old cursor must survive a failed query. SELECT INTO ARRAY reads the result completely before resizing an existing array. Empty results leave the array unchanged.

## Creating and changing schemas

VFP 9 offers to convert older DBFs when adding them to a database. X# rejects `ADD TABLE` if the table lacks a Visual FoxPro header with space for the database link. To migrate, convert a copy to a free Visual FoxPro table, verify its records, memo data and indexes, then add that copy. Existing legacy tables can still be used with their original drivers. The stored database path must fit in 261 bytes in the table code page without character substitution.

Use `CREATE TABLE` for DBF files. Embedded SQL does not support the VFP `CREATE DBF` synonym.

`CREATE TABLE` and `CREATE CURSOR` accept `CODEPAGE = n` before the field list or `FROM ARRAY`. The setting applies to the new DBFVFP file. Zero creates an unmarked file. Omit the option to use the current runtime defaults. The array must be two-dimensional with one row per field. Supply name, type, width and decimals, or use the 18-column result of `AFIELDS()` to include nullable and binary flags, field rules, defaults and AUTOINC settings. Indexes and relationships are separate schema objects.

For VFP fields, `AFIELDS()` returns the single-letter type in column 2. Column 5 reports nullability, column 6 reports `NOCPTRANS`, and columns 17 and 18 contain the AUTOINC counter and step. Binary storage alone does not set column 6. X# fields with Unicode, compressed or encrypted flags retain their extended type descriptors, including any other flags.

`FROM ARRAY` also accepts X# descriptors such as `C:0`, `C:B`, `I:+` and `C:0U`. The suffix and the array metadata both contribute flags. A positive AUTOINC step selects the supplied counter and step. A bare `I:+` starts at 1 with step 1. Unicode character widths are even byte counts and cannot be combined with binary storage. The compressed and encrypted flags are metadata only. Preserving them does not add compression or encryption.

**ALTER TABLE and other drivers.** Embedded SQL rebuilds tables using DBFVFP, including when the selected alias was opened through another driver. The replacement can use different field, memo and index formats. Back up the DBF and its sidecars before altering a legacy table. Verify the resulting schema and records and rebuild any driver-specific indexes before resuming use.

Inline `UNIQUE` creates a candidate index on database tables, free tables and cursors. The implicit tag uses the logical field name, with a ten-character limit (1888). Use an explicit table-level tag for longer names. `PRIMARY KEY` and `REFERENCES` require a database table (1580). An inline key can also declare a relationship, for example `ALTER TABLE orders ADD COLUMN pid I UNIQUE REFERENCES parents`. Omitting the parent tag selects its primary key. An explicit tag must be a primary or candidate index (1882). As in VFP 9.0.7423, declaring a relationship permits existing orphans and differing key types. Enforcement requires a separate RI policy.

A full `ALTER COLUMN field type` replaces DEFAULT and CHECK, including removing omitted rules. Independent indexes survive. A newly added DEFAULT runs once per stored row after copying the original fields. Adding AUTOINC without a default leaves existing rows at zero and reserves NEXTVALUE for the next append. Deleted rows participate in uniqueness checks (1884) and are excluded from CHECK validation (1582 for fields and 1583 for records). `NOVALIDATE` only skips evaluation of the new CHECK against existing rows.

X# also supports field defaults, field rules and record rules on temporary cursors. Free tables reject these declarations. For selective changes on a registered table or cursor, use `ALTER COLUMN field SET DEFAULT expression`, `SET CHECK expression [ERROR message]`, `DROP DEFAULT` or `DROP CHECK`. Use `ALTER COLUMN field NULL` or `NOT NULL` to change nullability. VFP 9.0.7423 rejects `SET NULL`, `SET NOT NULL` and `DROP NULL` with syntax error 10. A new field or table CHECK validates existing rows unless the statement ends in `NOVALIDATE`. Subsequent writes still enforce the rule.

Use separate ALTER statements for renames, table rules and individual key changes. Remove dependent index expressions or rules before renaming a column. Use `DROP FOREIGN KEY TAG childtag SAVE` to retain the child index and `ADD FOREIGN KEY TAG childtag REFERENCES parent TAG parenttag` to reuse it. A referenced parent tag cannot be dropped while the relationship exists.

## DEFAULT and CHECK in exchanged databases

Visual FoxPro 9.0.7423 stores inclusive comparisons in CHECK expressions as
`=>` and `=<`. X# accepts both spellings when loading stored rules. In a
database created by VFP, X# applied numeric and memo defaults and raised 1582
for a field rule and 1583 for a record rule, with the original error text. VFP
also applied defaults and enforced both rules when it opened the X# database
in the equivalent test with a character field in place of the memo.

New SQL-created DBFVFP memo fields use VFP's four-byte block pointer. DBFVFP
continues to read and write existing X# tables with ten-byte memo pointers,
and `ALTER TABLE` preserves the stored widths of existing memo fields. A new
memo field added by `ALTER TABLE` uses four bytes. DBFDBT, DBFNTX, and DBFCDX
keep their existing ten-byte default.

Legacy ten-byte DBFVFP tables need an explicit conversion before VFP can open
them. Create a replacement table with the same columns and append the old
records with `APPEND FROM OldTable`; new memo declarations use four-byte
pointers. Recreate indexes and DBC metadata as needed, validate the replacement,
then swap it into place. No migration is needed to keep using the legacy table
with X#.

## Candidate indexes and UNIQUE constraints

In FoxPro, `INDEX ON ... TAG ... CANDIDATE` and SQL `UNIQUE` constraints enforce uniqueness after reopening free and database tables. Building a candidate tag over duplicate keys fails with error 1884. A buffered duplicate causes `TABLEUPDATE()` to return false and `AERROR()` to report 1884. The edit remains pending. Ordinary `INDEX ... UNIQUE` suppresses duplicate keys in index navigation and permits duplicate rows.

Changing structural tags on a database table requires exclusive access to the table and write access to its DBC. A shared table raises error 110 and a read-only DBC raises error 111. The DBC can be shared. Changes update the owning DBC even when another database is active. X# preserves the previous tag on a failed replacement. Use `ALTER TABLE` for primary and related keys. Direct tag changes raise error 1577 for those keys. VFP 9 with `SET SAFETY OFF` can discard the old tag on failure or remove relationships when changing a tag.

**Upgrading earlier X# tables.** Reopen the table, select each intended candidate tag and check `CANDIDATE()`. Older builds could leave a standalone DBC candidate unregistered. Back up the files, scan the physical rows for duplicate keys, resolve conflicts and recreate affected tags with `CANDIDATE`. X# cannot infer the original intent from CDX flag `0x04` alone. On free tables `DBFVFP` interprets this structural flag as a candidate. `DBFCDX` and Comix-compatible drivers retain its `Custom` meaning.

**Migration note for legacy X# `DBFVFP` applications:** If an existing X# application created a Comix custom tag (`OrdCondSet` with `Custom := TRUE`) inside a structural CDX opened with `DBFVFP`, reopening that tag under `DBFVFP` now treats it as a candidate tag. Migrate such tables either by opening them with `DBFCDX`, or by moving custom tags into a non-structural CDX bag and rebuilding the structural CDX.

## SET FILTER and SQL

Across all embedded SQL dialects, `SELECT`, `INSERT ... SELECT`, `UPDATE` and `DELETE` follow Visual FoxPro 9 and ignore work-area filters, including those on both sides of a self-join and inside subqueries. `SET DELETED` still applies.

Earlier X# versions applied `SET FILTER` to some SQL sources. **Move any restriction you rely on into `WHERE` before upgrading.** Otherwise, SQL may read or modify more rows than before.

An active filter can still restrict which optimizations are available. Ordinary xBase navigation honors the filter during SQL callbacks and after the statement, including after an error. Restoring a source that started at BOF can evaluate its filter to find the first visible record.

Use [`XSharp.Parsers.ExpressionParser.TryParse(source, OUT VAR expression)`](../XSharp.Data/EmbeddedSql/Architecture.md#standalone-xbase-predicates) to parse a complete expression without executing it. SQL and standalone expressions share arithmetic, comparisons, calls, literals and logical precedence. Both accept dotted and bare logical operators. SQL rejects XOR during binding. The standalone planner binds typed keys without compiling macros. X# hexadecimal and binary integer literals, including bare `0x` and `0b`, parse successfully but remain ineligible for index probes.

When `items` is current, use `items->id`, `FIELD->id` or `_FIELD->id` to identify a field for standalone optimization. The planner accepts `id` and `items.id` as field references only when `RuntimeState.XBaseOptimizeImplicitFields` is `TRUE`. SQL name resolution and stored index definitions are unaffected. Explicit memory variables such as `m.id` can supply comparison values. References to other work areas decline optimization. The standalone parser does not accept three-part names such as `FIELD->items->id`.

The planner can use Integer, Numeric and Date comparisons, logical fields and fixed-width Character equality on eligible CDX tags. Short Character prefixes require ordinal ordering. Equality on matching `UPPER`, `LOWER`, `DTOS`, `LEFT` and `PADR` tags requires a full-width printable ASCII key, ordinal comparison and MACHINE tag collation. An indexed part of an AND can narrow the records to recheck. The caller still applies deletion visibility and the original predicate.

### DbEval and FOR conditions

With `SET OPTIMIZE ON`, `DbEval` and commands such as COUNT, SUM and REPLACE can use indexed FOR conditions or a field-only filter. This requires XSharp.Data and at least 1,024 records in DBFCDX or DBFVFP. Open the table exclusively or hold a file lock throughout the operation. Transactions and incoming relations use ordinary scans.

For `FIELD->id = 5 .AND. CheckRow()`, the index can narrow the scan before calling `CheckRow()`. Reversing the terms preserves the call on every visited record. The original block checks candidate records. Actions can edit the current row, update a later row or append a new match. Changed rows remain eligible for checking. A change to a bound value, order or comparison setting can return the remainder of the operation to an ordinary scan.

**Implicit fields are now opt-in.** To restore field-first planning for commands such as `COUNT FOR id = 5`, set `RuntimeState.XBaseOptimizeImplicitFields := TRUE` on the calling thread. It defaults to `FALSE` and survives data-session changes. Enable it only when bare names and dotted names matching the current alias refer to fields. If `id` is a captured local or `items.id` reads an object member, a field probe can skip matching rows. Use `NOOPTIMIZE` or pass `.T.` as the seventh argument to `DbEval` for ambiguous blocks. The option applies to both FOR and filter blocks during `DbEval`. Ordinary `SET FILTER` navigation is unchanged.

## Record position after UPDATE and DELETE

For single-table statements and joins with a target outside `FROM`, SQL
can use indexed WHERE conditions on the target to select candidate records.
On success the target stays on the last record examined, even if it was
deleted, failed a remaining WHERE condition or had no matching source row.
An index lookup that finds no candidates leaves the original position unchanged.
With `SET DELETED ON`, SQL still needs deleted candidates for positioning.
A tag filtered with `FOR !DELETED()` cannot supply those records, so the
statement may scan the table.

VFP 9 can still use a tag to position the target with `SET OPTIMIZE OFF`.
In X#, either `SET OPTIMIZE OFF` or the AppContext switch
`XSharp.VFP.EmbeddedSql.DisableOptimizations` forces a scan without index
seeks. On a nonempty table the target then ends on the last physical
record, even when no rows change.

## Temporary SQL indexes

Embedded SQL enables temporary sorted indexes and disk spilling by default in all dialects. Both settings apply to the executing thread across data sessions. Save and restore them in a `TRY ... FINALLY` when overriding them for one operation. `SET OPTIMIZE OFF` and the optimization-disable switch take precedence.

SQL can build a private sorted index directly over a stable source table or cursor, a filtered list of records or materialized join rows. It can reuse the index within the statement. The optimizer can decline a build for small or unstable inputs, when an existing index is preferable or when the cost or storage budget rules it out. No tags are attached to the source.

Set `RuntimeState.SqlOptimizeTemporaryIndexes := FALSE` to disable temporary sorted indexes. Opaque join keys also require both [expression index settings](#complex-expression-indexes). These keys can be evaluated earlier or more often and must depend only on the identified source.

### Disk-backed temporary indexes

Set `RuntimeState.SqlOptimizeTemporaryDiskIndexes := FALSE` to keep temporary indexes, hashes and their associated rows in memory. This does not control result cursor storage. Hash spilling works independently of `SqlOptimizeTemporaryIndexes`. Disk-backed sorted indexes require both flags. Set both to `FALSE` to restore the previous defaults.

SQL can spill joins, IN and NOT IN lists, correlated lookups, DISTINCT, UNION, GROUP BY and prepared UPDATE or DELETE matches. Keys and associated rows share the statement budget and can spill separately. Spilled indexes support the same key filtering, intersections, range probes and TOP ties as resident indexes. Reordered joins can restore input order on disk. Even a join with very few distinct keys can spill a long list of matches. SQL tracks estimated memory while rows are resident. Disk access adds further overhead. Use the `DistinctRows` and `HashSpill` benchmarks to compare representative workloads.

| Thread-local setting | Default | Meaning |
| --- | --- | --- |
| `SqlTemporaryIndexMemoryLimit` | 16 MiB | Estimated index memory per statement, including sort buffers and lookup blocks. Zero disables temporary sorted indexes and hash spilling. |
| `SqlTemporaryIndexDiskLimit` | 1 GiB | Maximum simultaneous scratch file bytes per statement, including merge inputs and outputs. Zero disables disk indexes. |

Limits are nonnegative 64-bit byte counts. The memory setting is an estimate for temporary indexes and their retained rows. Result cursors, source record lists, stream buffers and other query allocations are separate. A stateful operation may keep a complete in-memory partition when a value cannot be serialized or the initial spill fails. If an opaque value first occurs after migration, SQL retains that record in memory. Nested queries share the statement budget. Allow at least 64 KiB of available index memory for disk sorting. SQL can still prefer a scan or reject an unprofitable build.

When spilling, SQL stores keys, row positions and row data in private delete-on-close files in the system temporary directory. They can contain source data. Use a temporary directory appropriate for that data. If scratch storage fails before use, SQL can discard the build and continue with the ordinary plan. Source failures and errors reading an active index propagate without replaying writes. If a spill fails after the in-memory state has been released and SQL cannot safely continue, the statement reports the error.

## Complex expression indexes

`RuntimeState.SqlOptimizeExpressionIndexes` defaults to `TRUE` on each new thread. SQL can use a matching expression tag for SELECT, UPDATE and DELETE. The same applies to standalone predicates such as the FOR block in `DbEval`. Set it to `FALSE` to disable these probes. Existing specialized probes such as `UPPER(Name)` still work. `SET OPTIMIZE OFF` takes precedence.

```xsharp
INDEX ON Qty * Price TAG Amount
DbEval({|| ProcessOrder()}, {|| Qty * Price > 100})
SELECT Id FROM Orders WHERE Qty * Price BETWEEN 100 AND 120 INTO CURSOR Matches
```

The whole key must match, including operand order and literal case. Spacing, identifier case, redundant outer parentheses and qualifiers resolving to the same source can differ. `Price * Qty` does not match the example tag.

- Verified keys include addition, subtraction and multiplication of four-byte Integer and Numeric fields, including Numeric fields with decimals. A nonzero FloatDelta, a zero bound or a bound with magnitude at least 2^53 rules out a numeric expression probe. Currency, division and potentially overflowing integer products fall back to evaluation.
- Fixed-width character keys can combine concatenation, `UPPER`, `LOWER`, `LEFT`, `RIGHT`, `PADR` and `DTOS`. Standalone equality needs a full-width printable ASCII literal, ordinal comparison and MACHINE collation.
- Expression probes supply candidates. Keep the tag current and use the same evaluation settings when creating and querying it. The original predicate rechecks candidates and cannot recover rows missing from the index.

**Applications that previously enabled expression indexes for user functions must also set `RuntimeState.SqlTrustExpressionIndexes := TRUE`.** Trust defaults to `FALSE` and requires expression indexes to be enabled. It applies to both SQL and standalone predicates and also allows eligible opaque SQL keys. Enable it only for deterministic, side-effect-free functions that depend solely on their arguments and agree with the stored key. Calls can be skipped, reordered or repeated. Incorrect assumptions can omit rows from updates, deletes and actions. Both settings survive data-session changes. Restore them when borrowing a worker thread.

## Optimizer reporting

X# does not implement Visual FoxPro's `SYS(3054)` Rushmore optimization
reports. Calling `SYS(3054)` raises `NotImplementedException`.

## Single-row INSERT validation

`INSERT VALUES`, `FROM MEMVAR` and `FROM NAME` check field types on all drivers. Convert numeric text explicitly before inserting it into a numeric field. Incompatible values raise error 9 and explicit NULLs in nonnullable fields raise error 1581. Integer fields truncate fractions toward zero.

On DBFVFP, either assignment error consumes the reserved AUTOINC values, adds no row and leaves the target at EOF. Unknown columns and incorrect value counts fail before reservation and leave the target position unchanged.

## INSERT SELECT and FROM ARRAY conversions

X# accepts an empty one-dimensional array as a batch of zero rows and sets `_TALLY` to zero. An empty row inside a nested array is an error. Earlier rows remain inserted and the invalid row consumes no AUTOINC value.

Both forms preserve explicit NULLs in nullable fields and apply defaults
to omitted fields. A NULL in a nonnullable field raises error 1581, even
when that field has a default. On error 1581, both forms set `_TALLY`
to the number of successful inserts. On DBFVFP, the rejected row in
INSERT SELECT preserves FOUND() and leaves the next AUTOINC value
available. FROM ARRAY clears FOUND() and consumes that value.
If the target is empty, X# keeps both BOF() and EOF() true after this
error. VFP 9 clears BOF().

For Character and Varchar targets, `INSERT SELECT` right-aligns Integer,
Numeric, Float and Double values. It uses the projected decimal places
and `SET POINT`, reducing precision as needed to fit the field. For example,
with a decimal point, 12.3456 becomes `12.35` in C(5). If the whole number
cannot fit, the result uses scientific notation when space permits or fills
the field with asterisks. In C(3), 12345 becomes `***` and the row still
counts toward `_TALLY`.

X# keeps its existing text conversion for Currency in both forms and for
all numeric values in `FROM ARRAY`. The text starts at the left edge and
uses a decimal point regardless of `SET POINT`. Character fields add spaces
on the right. Varchar fields keep the shorter text. **A narrow field can
discard digits on the right without reporting an error.** Check the width
or supply explicitly formatted text when every digit matters.

VFP 9 first right-aligns Currency in 21 characters with four decimal places.
For other numbers in `FROM ARRAY`, it reserves at least ten characters
before the decimal point. It then copies the leftmost characters that fit,
which can leave a narrow field entirely blank.

| Input | Target | X# | VFP 9 |
|---|---|---|---|
| Currency 12.3456 in either form | C(12) | `12.3456` and five spaces | Twelve spaces |
| Currency 12.3456 in either form | V(16) | `12.3456` | Fourteen spaces and `12` |
| `FROM ARRAY` with 42 | C(6) | `42` and four spaces | Six spaces |
| `FROM ARRAY` with 12345 | C(3) | `123` | Three spaces |

Logical fields preserve Logical values. Character and Varchar values are
true only when the first character is uppercase `T` or `Y`. Leading spaces,
lowercase `yes` and the text `.T.` all produce false. Other non-NULL inputs,
including numbers, direct Memo fields and binary data, produce false.
To import numeric flags, use a Logical expression such as `flag <> 0`.
Cast a Memo to Character to apply the text rule.

Date and DateTime fields interpret Character and Varchar text using
`SET DATE`. For example, `02/03/2024` means March 2 under DMY and February 3
under MDY. Year-first text such as `2024-02-29` is valid under YMD.
Use a leading caret, as in `^2024-02-29`, to specify year-first order
regardless of the setting. Compact text such as `20240229` and the
string `"{^2024-02-29}"` produce empty values. The unquoted literal
`{^2024-02-29}` remains a typed Date.

Both fields use `SET EPOCH` for short years. The X# default of 1910 maps
`24` to 1924, while VFP 9 uses a rolling century window. Use four-digit
years to avoid ambiguity.

A typed DateTime assigned to Date loses its time. Timestamp text instead
produces an empty Date. DateTime accepts date-only text at midnight,
timestamps in the active date order, and time-only input on 1899-12-30.
Invalid text, direct Memo fields, binary data, numbers and Logical values
produce empty dates or timestamps. Cast a Memo to Character to parse its text.
DBFVFP currently stores an empty nullable DateTime as NULL. VFP 9 keeps
empty and NULL timestamps distinct, so `IS NULL` results can differ.

For Integer fields, X# keeps its existing rounding to the nearest integer
with midpoints away from zero. For example, 12.6 and -12.6 become 13
and -13. VFP 9 truncates them to 12 and -12.

## TIME() runtime compatibility

VFP 9 returns a 24-hour string such as `20:15:50` from `TIME()`.
Supplying a numeric argument, including zero, adds hundredths of a
second, as in `20:15:50.22`. Neither `SET HOURS` nor `SET SECONDS`
affects the result.

The X# VFP runtime currently ignores the argument and uses the configured
time separator and AM/PM settings. This difference arises before SQL
converts the returned string.

## Record position after INSERT SELECT

An unknown target column raises error 12 before the SELECT runs. If the
SELECT fails, its error takes precedence over a column-count mismatch.
Both failures preserve the previous values of `_TALLY` and `RuntimeState.Tally`.
If the SELECT succeeds but returns the wrong number of columns, error 2119
sets both counters to the SELECT result row count, even when zero.
No rows are inserted in any of these cases.

After validating the target columns, INSERT SELECT positions a nonempty
target on its last physical record, regardless of the active index, filter
or SET DELETED setting. It stays there if the query returns no rows or the
first row violates a constraint. Each successful append moves the pointer
to the new record. An invalid target column or column count leaves the
original position unchanged.

With no rows selected, VFP 9 can leave BOF() true even after moving from
the first record to the last. X# uses normal physical navigation, which
clears BOF() on a nonempty target. An empty target stays at record 1 with
both BOF() and EOF() true.

## Failed SQL writes on DBFVFP

A multi-row statement stops at the first write failure. Earlier successful
rows remain changed. An explicit transaction stays active, so the caller
can commit those rows or roll them back. A failed cascade rolls back the
parent change and all its dependent writes together. An outer commit that
fails during publication follows the separate transaction recovery rules.

The following results were observed on Visual FoxPro 9.0.0.7423 with a
duplicate key on the second row. The same UPDATE and INSERT SELECT counts
were observed with a field CHECK failure. Record lock conflicts in a second
VFP process produced error 130 for both UPDATE and DELETE.

| Failure | `_TALLY` | Target position |
|---|---|---|
| UPDATE or DELETE during a write | Previous value | Failing row |
| INSERT SELECT | Rows inserted | Last successful insert or the last existing record if the first row is rejected by a constraint |
| INSERT FROM ARRAY with a NULL violation | Rows inserted | EOF |
| INSERT FROM ARRAY with a duplicate key | Rows attempted, including the rejected row | EOF |
| INSERT VALUES, FROM MEMVAR or FROM NAME with a duplicate key | Previous value | EOF |

DBFVFP stages SQL field assignments together even on tables without
constraints. This deliberately differs from VFP when evaluating a later
assignment fails. For example, VFP left the first assignment in place
when a subsequent `CAST(... AS I NOT NULL)` raised error 2159 on an
unconstrained cursor. X# discards both assignments on the failing row.
Direct field writes retain their existing behavior.

These guarantees cover validation failures and recoverable transaction
errors. An ordinary DML statement has no durable undo journal. Use an explicit
transaction when all rows must commit together and roll back on error.

## Persistent relationships and referential integrity

CREATE TABLE stores FOREIGN KEY and REFERENCES relationships in the DBC and
creates structural CDX tags. NODUP makes the child tag a candidate tag.
Like VFP, defining a relationship alone does not enforce parent existence or
restrict parent updates and deletes. Removing a referenced parent table raises error 1577.
Remove the referencing child table first.

Visual FoxPro 9 opened the X# database and reported the expected child table,
parent table, and tags through ADBOBJECTS. X# read the same relationship from
a database created by Visual FoxPro 9.

### Detecting unsupported RI policies

Use `DBFVFP.GetRiDiagnostics(DbcManager.ActiveDatabase)` to inspect an open
catalog. It returns an array of `VfpRiDiagnostic` entries for problematic
operations, including the parent and child tables and tags, the declared
policy, trigger classification, reason and `BlocksWrite`. An empty result
means no catalog issues were found. The check reads relationship metadata
without opening the related DBF files. Structural tags and key compatibility
are checked separately when a rule needs them.

```xsharp
FOREACH VAR issue IN DBFVFP.GetRiDiagnostics(DbcManager.ActiveDatabase)
    Console.WriteLine(issue:ToString())
NEXT
```

The three RIInfo positions describe parent Update, parent Delete and child
Insert. Child key edits use the Insert policy with the child's Update trigger.
Each operation is checked independently. Empty policies and Ignore (`I`)
do not activate enforcement. Restrict (`R`) applies to all three positions.
Cascade (`C`) applies only to parent Update and Delete.

Visual FoxPro 9.0.0.7423 allowed writes with `RRR` and no triggers. DBFVFP
likewise reports missing triggers without blocking those writes. VFP runs
custom trigger code, so a custom trigger can allow or reject the operation.
DBFVFP cannot execute that code. For safety, it now rejects writes covered
by a custom trigger and a declared RI action, including edits to non-key
fields. A malformed policy with an active trigger also blocks the affected
operation. These failures use `EG_UNSUPPORTED` and `ERDD_UNSUPPORTED`.
Unrelated custom triggers retain their existing behavior.

DBFVFP identifies stock RI Builder calls by their trigger expression.
It cannot verify the stored procedure body. Before using an affected
database, review the diagnostics and regenerate stock RI Builder triggers
in VFP where their behavior matches the intended rules. Keep using VFP
for operations requiring custom logic. Reopen the catalog and tables after
changing policies or triggers. No file format conversion is required.

### VFP Restrict Insert

DBFVFP enforces Restrict Insert automatically for existing DBC relations with
an insert Restrict policy and the corresponding stock VFP RI Builder trigger.
It checks staged child appends and edits that change a child key, using the
matching trigger for each operation. Raw record writes and bulk transfers are
outside this support. Plain REFERENCES declarations without RI policies keep their previous
write behavior.
X# reads the rule as catalog metadata and leaves the DBC and its stored code intact.

Missing or deleted parents and NULL child keys raise error 1539.
A blank Character child key can match a blank parent key.

### VFP Restrict Update and Delete

DBFVFP reads the Update, Delete, and Insert policies in existing DBC relations.
With the corresponding stock VFP RI Builder trigger, it rejects a parent key
change or deletion while a live child record references the old key. Deleted
child records do not block these operations.

On a copy of the VFP 9 TasTrade database, both runtimes rejected deletion of
a customer referenced by an order. VFP reopened the database and read an
unrelated customer field edited by X#.

### VFP Cascade Update and Delete

DBFVFP follows stock RI Builder update and delete triggers with a Cascade
policy. A parent key change updates live children matching the old key.
Deleting the parent marks matching children deleted. Each parent change and
its dependent writes succeed or roll back together. Inside a transaction,
an unsuccessful cascade preserves earlier successful operations. A concurrent
change that would leave an orphan can still cause the outer commit to fail.

On a private copy of TasTrade, Visual FoxPro 9.0.0.7423 updated 12 products
when one category key changed. Deleting one order removed its live line
item. Both statements reported `_TALLY = 1`. The embedded SQL tests also
count only the parent rows directly affected by the statement.

Relationships can refer to the same table and can span several levels.
The checks use structural CDX tags with a candidate parent key. Direct Integer
and fixed Character keys and record-local character expressions are supported.
A matching child tag can be used for restrictions or deletion even when its
expression cannot be assigned during an update.

For a character parent key, VFP's RI Builder splits the new value into
substrings for the fields in the child expression. For example, with a
two-character region and four-character code, `UPPER(region) + code` maps
`FR1234` to `FR` and `1234`. Supported fixed-width terms include character
fields, `UPPER`, `LOWER`, `STR`, `DTOC`, `DTOS` and `TTOC`. The conversion
must reproduce the new key under the current date and numeric settings.

VFP's builder warns that generated expression updates may produce unexpected
results. DBFVFP rejects ambiguous or lossy assignments, including repeated
fields and unsupported transformations, and rolls back the cascade.
Custom triggers and stored procedure execution remain unsupported. The
database format is unchanged and no migration is required. Older writers
may ignore these policies, so use RI-aware writers for protected tables.

DBFVFP checks these rules when editing records and rechecks the final staged
changes before the outermost transaction commits. The commit combines staged
changes with the latest committed records. It holds the affected structural
CDX locks through publication or recovery. Ordinary DBFVFP writes use the
same locking protocol, including when a pending deletion is flushed. Writers
in separate X# processes must use the same CDX locking mode.

## String equality with SET ANSI and SET EXACT

Visual FoxPro 9.0.7423 defaults to `SET ANSI OFF` and `SET EXACT OFF`. For SQL `=`, `SET ANSI OFF` compares through the length of the shorter string, so `AB` matches `ABC` in either operand order. `SET ANSI ON` compares after padding the shorter string with blanks, so `AB` matches `AB` stored in a wider character field. xBase expressions such as `COUNT FOR` and `SET FILTER` use `SET EXACT` for this comparison.

With `AB` and `ABC` stored in a `C(6)` field, VFP returned these results.

| SET ANSI | SET EXACT | SQL `txt = "AB"` | xBase `COUNT FOR txt = "AB"` |
|---|---|---|---|
| OFF | OFF | Both rows | 2 |
| OFF | ON | Both rows | 1 |
| ON | OFF | `AB` only | 2 |
| ON | ON | `AB` only | 1 |

SQL `==` compares blank-padded values under both ANSI settings. GENERAL uses case-insensitive equality and invariant case-insensitive sorting. MACHINE orders decoded strings ordinally. Language-specific VFP collation weights and byte ordering for every OEM code page remain unverified.

### Two-table reproduction

```foxpro
CREATE CURSOR lhs (id I, txt C(6))
INSERT INTO lhs VALUES (1, "AB")
INSERT INTO lhs VALUES (2, "ABC")
CREATE CURSOR rhs (rid I)
INSERT INTO rhs VALUES (9)

SET ANSI OFF
SET EXACT ON
SELECT lhs.id FROM lhs, rhs ;
    WHERE lhs.txt = "AB" AND rhs.rid = 9 ;
    ORDER BY lhs.id INTO CURSOR cmp_result

SELECT lhs
COUNT FOR txt = "AB" TO lnCount
```

VFP and X# return IDs 1 and 2 with optimization enabled or disabled. In VFP, the xBase count is 1. Embedded SELECT uses index-based candidate pruning and evaluates remaining predicates with SQL comparison rules.

## DISTINCT aggregates

X# supports several DISTINCT aggregates in one SELECT, including `MIN(DISTINCT ...)` and `MAX(DISTINCT ...)`. VFP 9 reports error 1819 for these forms. For portable queries, omit DISTINCT from MIN and MAX and compute other DISTINCT aggregates in separate queries.

## Ties at the ordered TOP cutoff

X# includes every row tied on the `ORDER BY` keys at the cutoff for both `TOP n` and `TOP n PERCENT`. In Visual FoxPro 9.0.7423, `SET ENGINEBEHAVIOR` controls that behavior. Modes 70-80 include ties, and modes 81-90 stop at the requested row count. VFP 9 defaults to mode 90.

For five rows with scores `100, 90, 90, 80, 70`, both `TOP 2` and `TOP 40 PERCENT` with `ORDER BY Score DESC` give these results.

| Runtime mode | Scores returned |
|---|---|
| X# | `100, 90, 90` |
| VFP 9, `SET ENGINEBEHAVIOR 80` | `100, 90, 90` |
| VFP 9, default mode 90 | `100, 90` |

For a single table, `ORDER BY` can scan a matching CDX tag in either direction. This applies to a single 4-byte Integer, Date or Numeric ordering field (Numeric requires zero `FloatDelta`), direct non-memo field projections and simple predicates. A different active order, a filter, a relation or a selective bitmap keeps the existing access plan.

Without `TOP`, rows stream directly to the result cursor when the index preserves the original scan order within ties. Otherwise the engine buffers one group at a time to restore that order. The largest group can span the whole result when all keys are equal. Fixed-count `TOP` stops at the first key beyond the cutoff and keeps all ties in their original scan order.

Other eligible fixed-count ordered TOP queries use a bounded heap and evaluate all input expressions. Both strategies can retain the full input for all-equal keys. DISTINCT sets, group state and join inputs have separate memory costs.

Ordered `TOP n PERCENT` can use the same strategies for direct fields on a stable, exclusive DBF with `SET DELETED OFF` and no active order or filter. The engine needs an exact qualifying count from the table or a complete predicate bitmap. It rounds the limit up and uses fixed-count execution when the limit is at most one eighth of the qualifying rows. Other percentage queries, dynamic projection types, DISTINCT aggregate output and final UNION ordering retain full buffering. An engine-mode compatibility setting is deferred.

## Implicit MACHINE ordering of grouped text

Grouping treats trailing spaces as padding and keeps tabs significant. With `AB` and `AB` followed by a tab stored in a `C(6)` column, Visual FoxPro 9.0.7423 placed the tab group first when `GROUP BY` had no `ORDER BY`. X# sorts the trimmed byte keys and places the shorter `AB` key first. This implicit ordering difference is deferred.

## Work areas for automatically opened SELECT sources

SELECT restores record positions on existing source aliases. The X# extension TOP without ORDER BY retains its early stop position.

X# closes DBF work areas opened by SELECT when execution finishes or fails, including when a later source cannot be opened. Work areas already open before SELECT stay open on source acquisition failure.

In a VFP 9 check, a successful SELECT into a cursor left the automatically opened DBF alias open. A SELECT with an unknown field in its WHERE clause raised error 1806, left the DBF alias open, and kept the caller's work area selected. X# releases the DBF in both cases. When a source is missing, X# intentionally throws a runtime error and cleans up previously opened sources rather than displaying an interactive file picker dialog.

## Temporary cursor access

`CREATE CURSOR` and `SELECT` open temporary cursors exclusively, regardless of `SET EXCLUSIVE`. This includes read-only results. Changing `DBI_ISTEMPORARY` on an open table controls deletion on close and preserves its sharing mode.

SQL intermediates and `SELECT` results, including read-only cursors, start in memory on DBFVFP. This includes the FPT for text and binary Memo, General and Picture fields. Cursors with Blob fields start on disk. `CREATE CURSOR` reopens a physical DBF and any associated memo file.

The DBF and FPT each have an independent 1 MiB limit. The DBF limit includes the header and end-of-file marker. The FPT limit includes headers, block padding, free-space index pages and any replacement blocks allocated during edits. Crossing either limit moves only that file to disk. A failed spill leaves the previous memo value available.

A new structural CDX on an exclusive, nontransactional temporary DBFVFP cursor starts in memory, even when the DBF or FPT is on disk. All tags in that CDX share an independent 1 MiB limit. Each file moves to disk when it exceeds its own limit. Ordinary flushes and `REINDEX` can keep a small index in memory. Existing and independent index files stay on disk.

When a `SELECT` replaces its own source, it builds the result under a temporary alias in a spare work area. Once the query finishes reading the source, the open result takes its alias and work-area number without reopening the DBF.

SQL and the RDD enforce read-only access to `SELECT` results unless you specify `READWRITE`. The underlying DBF and memo files remain writable. Writing directly through `DBI_FILESTREAM`, `DBI_FILEHANDLE`, `DBI_MEMOSTREAM` or `DBI_MEMOHANDLE` bypasses this protection and can corrupt the cursor.

`DBF()` and `DBI_FULLPATH` return the cursor's logical path even when no file exists. `DBI_MEMOPATH` likewise returns the logical memo path. Requesting `DBI_FILESTREAM` or `DBI_FILEHANDLE` creates only the DBF if needed. Requesting `DBI_MEMOSTREAM` or `DBI_MEMOHANDLE` through any alias creates only the FPT if needed. Requesting `DBOI_FILESTREAM` or `DBOI_FILEHANDLE` creates only the selected CDX. Explicitly closing the memo file with `CloseMemFile()` or detaching the structural CDX writes that file to disk so it can be reopened. Direct writes through a physical handle or stream bypass `DbStream.Generation` and can invalidate cached index pages.

Schema changes that require physical files, transactional writes and clearing `DBI_ISTEMPORARY` materialize the DBF, FPT and structural CDX as needed. Closing the last alias removes the temporary files unless you cleared `DBI_ISTEMPORARY`.

### Opening another work area

Recompile with the updated FoxPro command definitions to get VFP selection behavior. `USE ... IN 0` and `USE ... IN n` apply the order on the opened alias and restore the caller's work area, including on failure. Select the new alias explicitly before editing it. On a shared table, `AGAIN` honors `NOUPDATE` and inherits read-only access from the original alias.

### Read-only work areas on exclusive tables

`USE (DBF("cities")) AGAIN IN 0 ALIAS otherCities NOUPDATE` opens a read-only work area on the same exclusive table in the current data session. X# requires `NOUPDATE` for this operation. The original can be writable or read-only. Ordinary file opens remain subject to the exclusive lock.

The built-in DBF driver supports plain free tables. DBFCDX and DBFVFP also support FPT memos and multiple independent CDX files, with or without a structural CDX. DBFVFP supports free tables, database members and temporary cursors. Temporary cursors can keep the DBF, FPT and structural CDX in memory across aliases. Independent CDXs stay on disk and survive closing the cursor. Database containers, Blob fields, custom tags, nonstructural candidate tags and detached structural indexes are ineligible.

The new alias inherits all open CDXs in the same order. Omit `INDEX` or name every independent CDX in that order, leaving the structural CDX implicit. For example, with `cities.cdx`, `names.cdx` and `regions.cdx` open, use `USE (DBF("cities")) AGAIN IN 0 ALIAS otherCities NOUPDATE INDEX names, regions ORDER TAG byname OF names`. Recompile with the updated FoxPro command definitions to validate an explicit `INDEX` list before opening the alias.

Visual FoxPro 9 propagates changes to the open index list across aliases. X# keeps the list fixed while readers are attached. Use `SET ORDER TO 0` to return to record order, or select a different tag independently in each work area. If a transaction has staged changes in a CDX that has since been closed, reopen that CDX or finish the transaction before using `AGAIN`.

The new alias starts unfiltered in record order. It can select any tag and has its own record pointer, filter, active order, direction and scopes. Closing the original alias leaves the other aliases usable. The exclusive lock lasts until the last work area closes and any pending transaction on the table finishes. Only temporary cursors delete their DBF, FPT and structural CDX files.

Regular, expression, conditional, unique and candidate tags use standard CDX semantics. Each work area compiles the tag expressions independently. The application must ensure that key and `FOR` expressions evaluate correctly in each area, particularly when they refer to aliases or external state.

Readers see pending field edits immediately, even when already positioned on the edited record. Visual FoxPro 9 can retain the cached row until the reader moves. Indexed navigation uses the saved keys until the writer saves the record. For example, after changing an indexed ID from 7 to 9, `SEEK(7)` can still find the row and its ID field reads 9. After the writer saves, `SEEK(9)` finds it. Pending appends have no index entry. SQL avoids index lookups on readers while the writer has pending record changes.

For DBFVFP, `ISTRANSACTABLE()` reflects the table's status on every alias. You can call `MAKETRANSACTABLE()` through either alias after saving or cancelling pending memo edits. Enabling transactions with readers attached saves other pending edits first. Database members participate automatically. Readers see the session's staged records, memo values and index keys, including changes made before attachment. Commit and rollback refresh all readers. Closing the writer keeps its transaction pending. Closing the last alias of a temporary cursor discards its changes and removes its files.

While readers are attached, memo edits use replacement blocks. Readers see pending edits, and cancelling an unsaved edit with `DBI_ROLLBACK` or `Refresh()` restores the previous memo. This protection lasts until the edit is saved or cancelled, even if the last reader closes first. Once released, those blocks can serve later edits.

[FlexFile3 version 2.8 FPT and DBV files](../XSharp.Rdd/FlexFile/Readme.txt) capture two per-thread settings when opened or created. Reopen the memo to apply changes. Native VFP memo files retain their existing layout.

- `RuntimeState.MemoReuse` defaults to `TRUE`. Exclusive handles reuse released space. Shared handles track releases for later reuse and append new allocations without trimming the file. Setting it to `FALSE` stops tracking and reuse while preserving existing indexes.
- `RuntimeState.MemoReadLock` defaults to `FALSE`. Enabling it locks ordinary shared memo reads and refreshes the record pointer, even with tracking off. Enabling both options permits shared reuse and truncation. **Only enable shared reuse when all concurrent readers use compatible locking.** A cached pointer can otherwise return another record's memo.

The first tracked range adds two index pages. The indexes grow as needed without scanning for old holes. An invalid or interrupted index update can disable reuse, so the file can still grow. Keep the pointer returned by each direct BLOB write and synchronize access to it. Avoid copying raw memo pointers between records.

Close the additional work areas and finish pending memo edits before using `PACK` or `ZAP`, changing the schema or database link, or clearing `DBI_ISTEMPORARY`. The same restriction applies to creating, detaching or rebuilding indexes and changing tag definitions or keys manually. Attached tables with memos reject raw record replacement (`PutRec`), direct block writes and independent memo file changes. Direct writes through raw streams or handles bypass read-only protection and cache updates.

If a save fails after writing CDX pages, readers report an index read error to avoid using keys that disagree with the DBF. Resolve the write failure, close the readers and run `REINDEX` on the original table before reopening them.

SQL resolves explicit aliases before underlying table names. If both levels of a correlated self-join alias the same table, X# binds the original table name to the nearest SQL source. In VFP 9.0.7423 that name can read the open work area's current record, so moving its pointer can change the result. Use the explicit aliases to get consistent results in both runtimes.

SQL self-joins and correlated subqueries use independent readers where possible. SQL readers inherit the source's active order and direction. SQL uses a snapshot for scoped orders and active conditional or unique tags. It can also copy rows when a table cannot share storage. `UPDATE ... FROM` takes a snapshot of each source that shares the target's storage, including explicit `USE AGAIN` aliases.

Self-referencing UPDATE intentionally differs from Visual FoxPro 9.0.7423 with optimizations both on and off. `UPDATE child SET amount = parent.amount FROM emp child INNER JOIN emp parent ON child.prev = parent.id` reads each parent's original amount in X#. For IDs 1 through 4 with parent IDs 0 through 3 and amounts 10, 20, 30 and 40, X# produces 10, 10, 20, 30. With row buffering, VFP produces 10, 10, 10, 10 as earlier updates propagate along the chain. On an unindexed cursor in mode 5, VFP raises error 26 at record 2. X# uses the same source snapshot in both modes.

## Default SELECT cursor alias and TOP extensions

In all six dialects, `SELECT` without an `INTO` clause leaves a read-only temporary cursor named `QUERY` selected, even for an empty result. This matches the alias and access mode observed in Visual FoxPro 9.0.7423. X# does not open an interactive Browse window.

A subsequent implicit SELECT replaces the alias `QUERY` in its existing work area. If `QUERY` is a source, X# reads it before replacing it. Replacement discards a temporary cursor's contents or closes an open table and releases its locks. The persistent table file remains intact. Specify a different destination to keep the existing alias open.

Applications that relied on the previous writable `QUERYRESULT` cursor can request it explicitly.

```foxpro
SELECT * FROM Customers INTO CURSOR QUERYRESULT READWRITE
```

X# takes `UNION` column names from the first `SELECT`, following the [VFP UNION documentation](https://vfphelp.com/help/html/822ef7c0-0c8e-43b8-ba98-5a4246a94c59.htm). VFP 9 can expose names from the last branch for `UNION` and ordered `UNION ALL`. Use matching aliases or sort by column position for portability.

An empty `LIKE ... ESCAPE ''` disables escaping for that expression. VFP 9 can reuse a previous escape character in this case. Use a nonempty escape string for portable results.

X# also allows `TOP n` / `TOP n PERCENT` without an `ORDER BY` clause (taking rows in scan order) and allows per-branch `TOP` clauses inside `UNION` queries as intentional extensions beyond VFP 9's stricter syntax rules.

X# accepts Memo fields in `COUNT`, `MIN` and `MAX`. VFP 9 can report error 1001 for `COUNT(note)` or a wrapped aggregate such as `LEN(MIN(note))`, and error 1822 for a direct `MIN(note)` or `MAX(note)`. Convert Memo values to Character before comparing them when targeting both engines.

X# accepts correlated subqueries directly in grouped `HAVING` and `ORDER BY` expressions. VFP 9 rejects these forms with error 1810. A projected scalar subquery referenced by its alias in `HAVING` works in both engines.

X# also accepts expressions in `GROUP BY` and `ORDER BY`, including `ORDER BY` expressions that are not in the SELECT list. Visual FoxPro 9.0 rejects them (errors 1806 and 1808) and accepts only result columns, by name, alias or position. X# also permits grouping by alias or position for computed text such as `EVL(txt,'n/a')`, `IIF(flag,'abc','ab')` and `STRTRAN(txt,'a','long')`. VFP 9 can reject these with error 2186 when building the sort key.

These examples use integer keys. Each portable form returns the same rows in X# and VFP 9.

| X# extension | Portable form | VFP 9 error for the extension |
|---|---|---|
| `WHERE (SELECT k FROM xp_keys) = grp` | `WHERE grp = (SELECT k FROM xp_keys)` | 1810 |
| `WHERE grp IN (SELECT k FROM xp_keys UNION SELECT k FROM xp_other)` | `WHERE grp IN (SELECT k FROM xp_keys) OR grp IN (SELECT k FROM xp_other)` | 1813 |
| `ORDER BY SUM(amt)` | Project `SUM(amt) AS total` and use `ORDER BY total` | 1808 |

## Filtered SELECT cursors and result materialization

For a single-table query, Visual FoxPro can open a second, read-only work area on the source DBF and apply a filter there. The result has its own alias and record pointer. Edits and appended rows in the source can become visible when the result is read again. An edit can also move a row into or out of the filtered result.

X# currently materializes every SELECT result cursor. It copies the rows into a separate cursor, so later source changes leave the result unchanged. Copying large results takes time and temporary storage. Support for filtered cursors is pending.

| Query | Visual FoxPro 9 | X# |
|---|---|---|
| `SELECT * FROM src` | Read-only `QUERY`, can share the source DBF | Read-only copy in `QUERY` |
| `SELECT * FROM src INTO CURSOR res` | Read-only, can share the source DBF | Read-only copy |
| `SELECT * FROM src INTO CURSOR res NOFILTER` | Read-only copy | Read-only copy |
| `SELECT * FROM src INTO CURSOR res READWRITE` | Writable copy | Writable copy |
| `SELECT * FROM src ORDER BY pk DESC INTO CURSOR res` | Read-only copy in the tested case | Read-only copy |

Use `NOFILTER` when you need a read-only copy in both runtimes. In VFP, comparing `DBF()` for the two aliases shows whether they share the same file.

```foxpro
SET DELETED OFF
CREATE CURSOR src (pk I, amt I)
INSERT INTO src VALUES (1, 10)
INSERT INTO src VALUES (2, 20)
SELECT * FROM src INTO CURSOR res
SELECT * FROM src INTO CURSOR snap NOFILTER

GO TOP IN src
REPLACE amt WITH 99 IN src
INSERT INTO src VALUES (3, 30)
GO TOP IN res
GO TOP IN snap
? DBF("src") == DBF("res"), res.amt, RECCOUNT("res")
? DBF("src") == DBF("snap"), snap.amt, RECCOUNT("snap")
```

Each line shows whether the DBF is shared, the first value of `amt` and the row count. Expect `.T. 99 3` for `res` and `.F. 10 2` for `snap` in VFP 9.0.7423. In X#, both cursors retained the original two rows with `amt = 10` in the first row, with SQL optimizations on or off.

The following VFP 9.0.7423 observations held with `SET OPTIMIZE` both ON and OFF. Other queries and indexes can lead to different choices.

- With `SET DELETED OFF`, a simple `SELECT *` shared the unindexed source DBF.
- With `SET DELETED ON`, the same query produced a copy. Adding an index on `DELETED()` allowed VFP to share the DBF again.
- With `SET DELETED OFF` and an index on `amt`, `WHERE amt > 15` produced a filtered cursor containing only key 2. We changed the amounts to 99 for key 1 and 3 for key 2, then appended `(3, 30)`. A new scan returned keys 1 and 3. Without the index, VFP made a copy that still contained only key 2.

## SELECT output, display and buffering options

In Visual FoxPro 9, `SELECT` supports interactive console/print output clauses (`TO FILE ... [ADDITIVE]`, `TO PRINTER [PROMPT]`, `TO SCREEN`), interactive display options (`PREFERENCE`, `NOCONSOLE`, `PLAIN`, `NOWAIT`), and per-table `WITH (BUFFERING = lExpr)` to read uncommitted buffered changes.

- `TO FILE`, `TO PRINTER`, `TO SCREEN`, `PREFERENCE`, `NOCONSOLE`, `PLAIN`, and `NOWAIT` are rejected as unsupported interactive/output options. These words remain usable as ordinary column names, table names, and explicit `AS` aliases.
- FoxPro `SELECT` accepts `WITH (BUFFERING = lExpr)` on individual `FROM` and `JOIN` tables. Without a hint, `SET SQLBUFFERING` applies (default OFF). False reads submitted rows, including changes staged in the current transaction. True includes pending table edits and submits a pending row before reading. Two references to a table-buffered alias can request different views. For a row-buffered alias, a true hint submits the row before either copy is read. `SET SQLBUFFERING` also controls the source tables of `UPDATE ... FROM` and `DELETE ... FROM`. The target sees its own pending edits. Nonlogical values, other hints and hints on derived tables, join groups, `UPDATE` or `DELETE` are rejected.

## AUTOINC seed and step

For nonnullable integer columns, AUTOINC defaults to a seed and step of 1. CREATE TABLE, CREATE CURSOR and ALTER TABLE evaluate NEXTVALUE and STEP once in the caller's work area, in column order. VFP truncates fractions toward zero and retains the low 32 bits. For example, 4294967297 becomes 1. After conversion, NEXTVALUE accepts zero and negative seeds except -2147483648. STEP must be between 1 and 255.

An append fails with numeric overflow if advancing a 32-bit AUTOINC counter would exceed its representable range. As observed in VFP 9.0.0000.7423, the failed append adds no row and leaves the work area at EOF. Counters reserved before the exhausted column advance in field order. The exhausted counter and later counters retain their values.

## Direct CDX tags on Float and Double fields

Direct Float (`F`) and Double (`B`) tags use the same eight-byte keys as Numeric (`N`) tags, plus a marker byte for nullable keys. Standard Numeric tags need no conversion.

Recreate any CDX containing direct Float or Double tags built by older X# versions. X# rejects incompatible key widths on open, and `REINDEX` preserves the old width. Even a tag with the correct width can contain raw field bytes and silently miss matches.

Before upgrading, save all tag definitions and back up the table and its indexes. With the table closed, move the affected CDX aside. Open the table exclusively and recreate all tags in that CDX before using the table.

## Direct CDX tags on Currency and DateTime fields

Direct DBFVFP tags use signed scaled Currency keys and DateTime keys that include the time of day. X# opened tags written by Visual FoxPro 9.0.7423 and matched the reference results for signed Currency seeks, a soft-seek miss, NULL ordering, and duplicate DateTime keys on the same day. Visual FoxPro also opened X#-generated tags and found the expected Currency and DateTime records.

Rebuild direct Currency or DateTime tags created by older X# versions with REINDEX before relying on their ordering or seeks. Embedded SQL continues to evaluate these predicates without direct Currency or DateTime seek pruning.

## Dynamic SQL names and macro text

User `#translate` and `#xtranslate` rules apply before SQL commands capture their text. Use matching compiler and header versions. Older FoxPro headers can rewrite `CAST` and `VARTYPE` inside SQL.

The FoxPro compiler and runtime macro compiler recognize `CAST` and `VARTYPE` directly, including in `EVALUATE()`. In FoxPro expressions, `CAST` accepts and ignores `NULL` and `NOT NULL`. SQL enforces these clauses. FoxPro `VARTYPE` defers its first argument so an undefined variable returns `"U"`. Use `@@VarType` for an ordinary function call.

The parser limits nesting and consecutive unary prefixes to 128 and flat operator chains to 512 operators per precedence level. These limits allow long comma-separated lists. SQL macro expansion is bounded to 64 passes and 1,048,576 characters.

Embedded SQL expands `&variable` once the command reaches the SQL runtime. Character variables can supply names or SQL fragments, with an optional dot marking the end of the variable name. Name positions such as `FROM` and `INTO CURSOR` can also evaluate a parenthesized character expression as a single name.

Keep the command-routing keywords visible in source. For example, `SELECT &columns FROM (tableName) &tail` reaches the SQL parser, but a macro that supplies the initial `FROM` keyword may be handled by the ordinary FoxPro command rules. INSERT VALUES still passes its compiled value expressions directly.

## Shared DBFVFP locking

**Deployment requirement.** Stop all writers and close their tables before
upgrading. Deploy the corrected runtime to every X# DBFVFP application that
shares these files, then reopen the databases. Older DBFVFP writers can lock
a different byte for the same record and overwrite a concurrent change.
Recompile FoxPro applications using the updated command definitions for
`UNLOCK RECORD 0`. No table conversion or index rebuild is needed.

Native Visual FoxPro 9.0.0.7423 and DBFVFP use the header lock byte
`0x7FFFFFFE` for VFP tables and for older FoxPro tables with a structural
CDX. Record locks count down from this byte by record number. The file
lock covers the header and the record lock range for the table layout.
Older FoxPro tables without a structural CDX use `0x40000000` and the
physical record offset. A separate CDX does not change this selection.
The DBF, DBFNTX and DBFCDX drivers retain their own locking schemes.

`RLOCK("0", "customers")` reserves the header against competing appends.
`UNLOCK RECORD 0 IN customers` releases just that reservation. Ordinary
`UNLOCK` releases all locks for the selected table. An append can reuse
an explicit header or file lock. A transaction can retain the underlying
lock until the outermost commit or rollback.

These locks coordinate writers. Readers can still access locked tables.
Use FoxPro CDX locking when sharing indexes with VFP. The VFP runtime
enables it by default.

## DBFVFP row and table buffering

Use `SET MULTILOCKS ON` before `CURSORSETPROP("Buffering", mode, alias)`. Use `CURSORSETPROP("Buffering", mode, 0)` to set the session default for subsequent `USE` commands, including read-only opens. `CREATE TABLE`, `CREATE CURSOR` and implicit SQL opens start in mode 1. Each work area owns its pending changes. Modes 2 and 4 use pessimistic locking. Modes 3 and 5 use optimistic locking.

| Mode | Lock an existing record | Submit changes |
|---|---|---|
| 1 (default) | Ordinary RDD locking | Ordinary RDD writes |
| 2 / 3 | On edit / on submission | When leaving the row, on close or with `TABLEUPDATE()` |
| 4 / 5 | On edit / on submission | Explicitly with `TABLEUPDATE()`. Closing discards pending changes. |

Keep `SET MULTILOCKS ON` while any work area uses buffering (1589). Reapplying a row mode submits the current edit. Switching between modes 4 and 5 preserves pending changes. Submit or revert them before leaving table buffering (1545). Calling `CURSORSETPROP("Buffering")` restores mode 1 on the current alias, even when the session default differs. View-only properties such as `SendUpdates` and `WhereType` raise 1468 on local tables and cursors.

On a free table with row buffering, `PACK`, `ZAP`, `INDEX ON` and `REINDEX` submit the current row first. With table buffering, only `REINDEX` is allowed, and only after all edits have been submitted or reverted (1579). `PACK` on a cursor raises 1115 outside table buffering. Removing an ordinary tag leaves pending edits intact.

A newly acquired record lock refreshes the clean snapshot for that alias. Pending edits keep their original values for conflict detection. A competing record lock can prevent an edit or submission (109). An explicit `RLOCK()` survives submission or revert, including when the edit already acquired a lock. Buffered aliases can use record and file locks held on the same table in their data session. Releasing a covering lock with `UNLOCK` from any alias processes pending row writes in reverse opening order. If an older alias still has an unflushed write to the same record, its whole row can replace a newer buffered edit, even when the aliases changed different fields. Flushing the writer first can instead cause an optimistic conflict (1585). In mode 4 the edit stays pending and requires a new lock before submission (1502), even for a forced update. Under a file lock, mode 2 submits successful changes to existing rows immediately. Appends remain pending.

During `UNLOCK`, X# publishes the winning image once to keep CDX keys and memo references consistent. With two competing pending edits and an older unflushed indexed or memo writer, X# raises 1585 before publishing an intermediate image. VFP can publish the newest edit before detecting the conflict. X# checks candidate keys on direct `REPLACE` and can reject a duplicate before `UNLOCK`, leaving the sibling edit pending.

An explicit `TABLEUPDATE()` publishes the buffered image while an unflushed sibling keeps its pending values and locks. When that sibling later saves, its whole row wins. X# retains memo blocks referenced by surviving writers or transaction images and updates the writers' saved index-key baselines after publication. This keeps reopened CDX keys consistent with the final DBF values. VFP 9 can leave stale or duplicate index entries in this sequence.

Closing the locking alias keeps its locks available to other open aliases of the same table in the data session. This includes implicit locks on discarded mode 4 edits. Release the locks through a remaining alias or close the last alias. Transaction protection can last until the outer transaction ends.

An unbuffered append to a shared table validates pending table-buffered appends on other aliases in the same session and submits pending row-buffered appends. Submission starts with the most recently opened alias. If another alias violates a candidate key (1884), check the writer before retrying. The direct append can succeed while the conflicting row remains editable. When the writer opened first, VFP can delay publishing its row and renumber it on correction. X# keeps the accepted record number and publishes the row immediately, subject to the current transaction.

`SET AUTOINCERROR` and `CURSORSETPROP("AutoIncError", value, 0)` set the default for new work areas. In FoxPro, each data session has its own `AUTOINCERROR`, `MULTILOCKS` and `SQLBUFFERING` settings. Use the alias property to change an open table or cursor. With the default ON, supplying an AUTOINC value raises 2088. `INSERT FROM ARRAY` consumes the reserved key even on rejection. Other INSERT forms reject an explicit key before reserving it. With OFF, the generated value stands and the field is marked assigned. A failed SQL UPDATE keeps the failing row unchanged, including earlier assignments, while `REPLACE` retains successful clauses.

Defaults see the new row in field order, including earlier supplied values and defaults. Field checks run on assignment. `APPEND BLANK` lets you fill required fields before leaving the row. Deleted rows skip field and record checks. Candidate tags enforce uniqueness only for rows matching their `FOR` condition. Checks use pending field, memo and deletion values. A null candidate key still raises 1886 even when the row falls outside the condition. Recalling a row schedules field checks again. Leaving a row also checks record rules and candidate keys against pending edits. When transferring a candidate key between rows, submit the row releasing the key first. A successful field check stands even if a later assignment changes another field referenced by the rule. Invalid memo types and disallowed nulls leave the previous value and state intact. A failed check on an existing edit leaves it available for correction. An invalid field in `INSERT` rejects the new row. A cascade that would overwrite a pending child edit fails with 1585.

`TABLEUPDATE(0)` submits the current row. `TABLEUPDATE(1)` submits all edits and stops at the first rejection. `TABLEUPDATE(2)` continues after optimistic record conflicts (1585). A lock, validation or write failure stops the batch and leaves later edits pending. The error array then contains `-1`, even when earlier records conflicted. The cursor stays on the last row attempted. Successful rows stay submitted. Declare a FoxPro array before calling `TABLEUPDATE(2, .F., alias, failedRows)` or `TABLEUPDATE(2, .F., alias, "failedRows")`. Both forms resize the same array in place. Optimistic conflicts produce a one-dimensional list of rejected record numbers. When there is no conflict list, the result is a 1 by 1 array containing `-1`. A name that does not refer to an array raises 232 before submission. An invalid argument such as a numeric literal raises 11.

Use `AERROR(errors)` for the code, message, context and work area. For a duplicate candidate key (1884), the third element contains the tag name. A successful read or revert preserves the last buffering error in that data session. X# isolates these errors by data session. VFP can return an earlier error from a different session. After a partial `TABLEUPDATE(2)`, X# reports the current rejection, including a write conflict (1585). VFP can leave an earlier error in `AERROR()`. Use the error array to identify the rejected rows.

**Pessimistic updates replace the entire row.** After a mode 4 edit loses its lock, reacquiring the lock and calling `TABLEUPDATE()` can overwrite intervening changes, including memo fields you did not edit. No force flag is needed. Use optimistic buffering when you need conflict detection.

On an unbuffered cursor, VFP 9 can allow `GETFLDSTATE()`, `OLDVAL()` and `CURVAL()` after creating an index, even after removing the tag. In X#, creating an index alone does not enable these functions (1586). Enable row or table buffering before using them.

In modes 2 and 4, `OLDVAL()` and `CURVAL()` share a snapshot of the stored row. The first call, validation or transaction entry can capture it. In modes 3 and 5, `CURVAL()` reads the current stored values. On conflict (1585), compare `OLDVAL("qty")`, `CURVAL("qty")` and the pending field value. `OLDVAL()` can capture the original row before the first edit. `SKIP 0` preserves that original even if another writer changes the stored row. In modes 2 and 3, a clean `TABLEUPDATE()` or transaction commit also preserves it. Rollback clears the clean snapshot. Both functions accept expressions such as `"qty * price"`. At EOF and on a pending append, valid expressions return NULL and missing names raise 12. A forced retry can overwrite another writer's changes. `TABLEREVERT()` discards the current edit and `TABLEREVERT(.T.)` discards all pending edits. AUTOINC reservations remain consumed. If an append fails during publication and its outcome is uncertain, check the stored record before reopening the table. The work area blocks automatic replay to avoid duplicates.

`GETFLDSTATE(-1)` returns the state of the deletion flag followed by the field states. `SETFLDSTATE(-1, state)` sets all these states together, leaving the data and deletion flag unchanged. Use states 1 and 2 for existing rows and 3 and 4 for pending appends. With table buffering, start with `GETNEXTMODIFIED(0)` and pass each returned number back until it returns zero. Enumeration refreshes pending append positions after shared appends before comparing a positive offset. The current record stays selected. The optional third argument `.T.` skips validation. A row first appears after validation and stays listed through subsequent edits. At EOF, setting a valid state succeeds without creating an edit.

`INSERT`, `UPDATE` and `DELETE` prefer an exact alias. A file name or database table reference uses the most recently opened matching DBFVFP alias in the data session. A read-only target raises 111 even when no rows match.

Before binding columns or reading sources, these commands submit the current row buffer or validate the current table-buffered edit. This also applies when the statement fails validation or matches no rows. With row buffering, an indexed target restriction in an inner join can limit which rows are visited. The last visited row can remain pending. This affects what `TABLEREVERT()` undoes. `INSERT ... SELECT` checks each new row and submits it in row buffering mode. `INSERT ... VALUES` and the final row of `INSERT FROM ARRAY` can stay pending. With table buffering, SQL also checks pending edits and appends against the predicate.

`APPEND FROM` prepares the current edit and checks that `FOR` returns a logical value on the destination before opening a DBF or CSV file (1127). Row buffering submits each accepted row, including the last. If an imported row fails a field check or candidate key validation, the destination moves to EOF and `_TALLY` counts earlier accepted rows. An empty import leaves the pointer on the last record if one exists.

DBF imports match fields by name, preserve deletion markers and evaluate `FOR` on the source. The scan stops at the original record count, including when a table imports from itself. Deleted source rows remain outside indexes filtered by `!DELETED()`. With `AUTOINCERROR ON`, a matching generated key raises 2088 before scanning or reserving a key. Use `FIELDS` to omit that column. Rows rejected by `FOR` consume generated keys. With a matching source key and `AUTOINCERROR OFF`, VFP 9 can store zero after a filtered row. X# keeps generating distinct keys.

DBF character fields and CSV numeric cells accept a numeric prefix, including scientific notation. A comma ends the number. CSV currency accepts a leading dollar sign and stops at an exponent. DBF memo fields mapped to numeric columns assign zero.

CSV date fields accept `YYYYMMDD` and month/day/year with a literal year. Datetimes accept `YYYYMMDDhhmmss` or a date in the current `SET DATE` order with an optional time. Invalid values assign a blank.

CSV imports skip memo fields, consume the input column for a generated key and leave omitted fields blank. A trailing separator omits the final field. A quoted empty cell assigns a blank. Doubled quotes are retained. Integer fields truncate fractions toward zero. `FOR` sees the converted destination values and the generated key after field checks. Rejected rows consume their keys and leave no pending edit.

`APPEND FROM ARRAY` skips memo fields and leaves omitted fields blank. Its `FOR` clause sees the proposed field values. The last row can stay pending. On a duplicate key during import, `_TALLY` counts the rejected attempt. For a disallowed NULL or read-only key, `_TALLY` counts only earlier accepted rows. Those rows survive a rejection.

Ordinary `UNIQUE` tags keep the first indexed owner of a key. Changing that key leaves suppressed duplicates hidden. If `TABLEUPDATE(0)` publishes a duplicate while its original owner is still pending, both rows are visible in index order, with record number breaking the tie. `INDEXSEEK()` sees the last validated key. A miss clears `FOUND()` and keeps the current row, even when movement was requested. A moving hit validates the edit before moving to the matching record. `KEYMATCH()` checks the current change and can submit a row buffer while preserving the original position, order and `FOUND()`. It ignores `SET FILTER` and `SET DELETED` but respects the tag condition. At BOF and EOF, `FOUND()` is false until movement returns to a record.

When creating a CDX tag, DBFVFP evaluates the expression at EOF with a synthetic nonblank string for each text memo. This gives `LEFT(payload, 10)` a width of 10. Data-dependent expressions can still yield different widths from VFP, especially when evaluation at EOF skips a branch. VFP also retains widths for some nested expressions that X# evaluates to shorter strings, such as `RIGHT(LEFT(payload, 10), 20)`. Use `PADR(expression, n)` to set an explicit width when needed.

Recreate undersized tags from earlier X# versions with `INDEX ON ... TAG ...`. `REINDEX` keeps the stored width. If a key exceeds it, `REINDEX` fails with error 2199 and leaves the original index intact.

Table-buffered appends have negative identifiers until submitted. Reverting the newest unlisted append allows its identifier to be reused. Reverting a listed append individually preserves the gap. A full revert or a successful submission that leaves no pending edits restarts numbering at `-1`. Use `RECNO() < 0` to identify a pending append and `DbGoTo(id)` to return to it. `RECNO(alias)` and `RECNO(area)` report the same signed identifiers without changing the selected work area. In FoxPro SQL, `RECNO()` reads the signed identifier from the reader. `RECNO("alias")` reads the named work area at its own position.

**Migration from earlier beta builds.** Replace `FoxRecNo()` calls with `RecNo()` and recompile applications and libraries that call `XSharp.VFP.Functions.RecNo()`. Its return type changed from `DWORD` to `INT`. Use a signed variable to save the result. `XSharp.RT.Functions.RecNo()` still returns the unsigned work area position.

For a free table or cursor, call `MAKETRANSACTABLE()` before enabling table buffering on any alias to avoid error 1579. Row buffering permits enrollment. On participating tables, `TABLEUPDATE()` inside a transaction stages the changes. `END TRANSACTION` leaves unsubmitted edits pending. `ROLLBACK` restores the edits at entry to that transaction level. If the entry row had unvalidated changes, rollback returns to that row and restores its validation status for `GETNEXTMODIFIED()` and nonmoving `INDEXSEEK()` probes. Otherwise it follows a surviving pending append by identity. A submitted row keeps its physical position, moving to EOF if that position disappeared. Rolling back the only append leaves `BOF()` false until repositioning. Change buffering modes or revert table buffers outside the transaction (1593).

Support covers local DBFVFP tables and cursors. Disable buffering before raw record writes, memo file imports or schema changes. Buffered SELECT sources use snapshots and pending ordered navigation can rebuild keys for the whole table. Remote updates, arbitrary trigger programs, XML updategrams, provider-specific update hooks and automatic form or grid buffering are outside this implementation.

A rejected checked record write restores its native image and CDX keys before releasing locks or restoring the cursor position. The buffered edit stays available for correction, an explicit `TABLEUPDATE()` retry or `TABLEREVERT()`. Cleanup does not retry the rejected write.

A save can accept a record before header, memo or lock cleanup fails. `TABLEUPDATE()` then returns false and reports the cleanup error, but accepted rows are clean and cannot be reverted. Later rows in a batch remain pending. A subsequent `TABLEUPDATE()`, including at EOF or with no pending rows, retries unfinished cleanup without writing accepted rows again. This also applies when an implicit cascading transaction has committed before its cleanup fails. A memo release that reported an error is never retried by block address because another writer may already have reused it. A failure before release can therefore leave space unreclaimed. The injected storage-failure tests establish X# recovery behavior; equivalent VFP storage failures have not been compared.

## Transactions

Each `DataSession` has one transaction spanning all participating `DBFVFP` tables. Tables in any open DBC participate automatically, including tables opened after `BEGIN TRANSACTION`. Switching databases does not change the transaction. Free tables and temporary cursors opt in with `MAKETRANSACTABLE()`. Aliases of the same physical table in that session share staged changes. Writes to unenrolled tables survive rollback. Other RDDs do not participate.

`TXNLEVEL()` supports five levels. A nested `END TRANSACTION` merges changes into its parent. A nested `ROLLBACK` discards the current level. Errors 1590, 1591 and 1592 signal overflow or unmatched commands. DBF records, record counts, CDX pages and memo references are staged until outer commit. `AUTOINC` counters advance even on rollback. Restricted DDL and maintenance operations raise error 1593. X# permits `CREATE CURSOR`, `CREATE TABLE ... FREE`, `REINDEX` and operations on unenrolled free tables.

DBFVFP retains physical write protection through the outer transaction, including after an explicit unlock. Rollback restores the record, header and file locks held at entry to that level, including when there were no writes. Commit preserves explicit locks still held. Trying to replace record or header locks with a file lock in a transaction raises 1594. Closing and reopening a staged table preserves its original sharing mode. An exclusive request can fail if another alias remains open. To change the sharing mode, close and reopen the table after the transaction ends.

### Local .NET transaction scopes

All runtime dialects can use `XSharp.RDD.DbTransactionManager.BeginScope()`. It starts a transaction immediately in the current data session. The table participation rules above apply to both local scopes and System.Transactions. Outside FoxPro, use `DbTransactionManager.MakeRddTransactable(rdd)` to opt in a free DBFVFP table or temporary cursor. Check its return value before writing. **Writes to unenrolled tables survive rollback.**

```xsharp
BEGIN USING VAR txn := DbTransactionManager.BeginScope()
    UPDATE accounts SET balance = balance - 100 WHERE id = 1
    UPDATE accounts SET balance = balance + 100 WHERE id = 2
    txn:Commit()
END USING
```

`Commit()` immediately publishes an outer transaction or merges a nested level into its parent. `Rollback()` immediately discards the current level. Leaving the block with an unfinished scope rolls it back, including when an exception escapes. A repeated `Dispose()` is harmless. `Level` reports the scope's original nesting level and `IsActive` indicates whether it still owns that level.

Use the original thread and data session and finish innermost scopes first. Scopes may nest inside another scope or a manual VFP transaction, sharing the five-level limit. Manual transaction commands are blocked while a scope owns the current level. `DbTransactionManager.CurrentLevel` and `LastOutcome` report session state. If recovery is required, the runtime releases scope ownership and leaves the outstanding levels for explicit recovery as described below.

### Explicit System.Transactions enlistment

Reference `System.Transactions` on .NET Framework. Set `ReadCommitted` explicitly. The default `TransactionScope` isolation level is `Serializable`, which DBFVFP cannot guarantee. See the shared read guarantees below.

```xsharp
USING System.Transactions
USING XSharp.RDD

VAR options := TransactionOptions{} { IsolationLevel := IsolationLevel.ReadCommitted }
BEGIN USING VAR scope := TransactionScope{TransactionScopeOption.Required, options}
    DbTransactionManager.EnlistTransaction(Transaction.Current)
    UPDATE accounts SET balance = balance - 100 WHERE id = 1
    UPDATE accounts SET balance = balance + 100 WHERE id = 2
    scope:Complete()
END USING
```

Call `EnlistTransaction(Transaction.Current)` before the first database operation that needs to participate. An ambient transaction alone leaves the session independent. Enlistment requires an idle session. Repeating the call for the same transaction is safe. `IsEnlisted` reports whether .NET controls the session. Use one synchronous thread and one data session per transaction. All participating DBFVFP tables in that session share one transaction level, including tables in different databases.

Nested `Required` scopes join that level. Every scope must call `Complete()` for the transaction to commit. Omitting it in a child aborts the whole transaction. Publication occurs when .NET requests the final commit. A timeout blocks further use in the aborted transaction and delays physical rollback until active operations have released their leases.

While enlisted, the session rejects manual transaction commands, local scopes and database access under `RequiresNew` or `Suppress`. Use another data session for independent work. Detached transactions, async flow, parallel work, distributed promotion and additional durable resources are unsupported. Handle a refused enlistment before issuing writes. The session's existing durability setting still applies.

Check `DbTransactionManager.LastEnlistmentError` for a callback failure, including cleanup failures after a successful commit. The next successful enlistment clears it. An unresolved publication decision raises `TransactionInDoubtException`. Check `DbTransactionManager.RecoveryPending` and `DecisionPending` and resolve the decision before retrying any work.

### Handling failures

The outer commit prepares all tables and indexes before publishing changes. If publication fails, X# restores DBF records, file lengths, CDX pages and original memo references. Inspect `XSharp.RDD.DbTransactionManager.LastOutcome` in the same session after an error.

- `Committed` means publication completed. Replaying the writes could duplicate them.
- `RolledBack` means the outer transaction was undone.
- `RecoveryPending` keeps the affected level active and protected. Check `DbTransactionManager.DecisionPending` first. If true, follow the decision-resolution procedure below. Otherwise correct the restoration or rollback failure and issue `ROLLBACK` again.
- `None` means no outer outcome is available. Check `TXNLEVEL()` for an active parent.

If `CleanupPending` is true, call `DbTransactionManager.RetryCleanup()` after recovery to retry unfinished resource releases or workarea refreshes. This does not repeat publication. A new transaction also retries pending cleanup before it starts.

### Shared DBFVFP reads during commit

On local Windows files, cooperating X# processes protect each shared DBFVFP read against transaction publication and physical restoration. An embedded SELECT retains protection for every table it reads through the end of the outer statement, including joins, derived tables, UNION branches and subqueries. Separate reads or statements can straddle a commit. Ordinary nontransactional writes still follow the usual shared-access rules.

A publisher waits for readers using the normal bounded lock timeout. Commit preparation also uses this wait when opening a related table that another process is publishing. If a reader encounters a publishing table it receives a lock error (`EG_LOCK_ERROR`, `ERDD_WRITE_LOCK`) immediately. Retry the whole statement only when repeating its expressions and side effects is safe. A failed physical restoration keeps the affected tables protected until recovery succeeds.

Upgrade every participating X# process together for this guarantee. No table conversion or index rebuild is needed. Older runtimes and native VFP do not participate automatically. In a VFP 9 probe during a paused X# commit, VFP read the new indexed row and memo from the first table and the old row from the second. Its record and file lock attempts failed. After commit, VFP found the new key and memo. In the reverse test, X# read the original row during a native VFP database transaction and could not lock the row even after VFP issued `UNLOCK`.

Cooperating Windows readers can use `LockFileEx` with `LOCKFILE_FAIL_IMMEDIATELY` for one shared byte at offset `0x0001000000000000` in each DBF before reading it. Keep every lock until the statement ends and release all on failure. Publishers reserve the same byte exclusively on all affected tables in path order before writing, through completion or restoration. A publisher waiting for other processes to release the data byte also requests an exclusive lock on the next byte (`0x0001000000000001`). Before taking a new statement lease, probe that second byte with a shared lock and release it immediately. If the probe fails, report contention. An existing lease remains usable. Short individual RDD reads continue to use only the data byte. Both offsets lie beyond EOF and leave native record, header and file locking unchanged.

Cross-machine SMB coordination is unverified. By default the undo journal is temporary. Process termination during publication or restoration in this mode can leave files inconsistent and requires external recovery.

### Optional durable transaction publication

Durability defaults to OFF in each data session. Enable it before BEGIN TRANSACTION with this X# extension.

```xsharp
SET TRANSACTION DURABILITY ON
BEGIN TRANSACTION
    UPDATE customers SET active = .T. WHERE id = 42
END TRANSACTION
SET TRANSACTION DURABILITY OFF
```

The corresponding logical property is `XSharp.RDD.DbTransactionManager.TransactionDurability`. Change it only when idle with cleanup complete. Existing transaction enrollment rules still apply. The outermost durable commit forces recovery data and published changes to storage independently of SET HARDCOMMIT.

Writable DBFVFP tables, memo files and index bags may span directories and databases on one local fixed NTFS volume. Use trusted data directories with write access restricted to trusted application accounts. Recovery checksums detect damage and do not authenticate the writer. Avoid reparse points, hard links and alternate paths to the same files. Use consistent physical paths and compatible Windows object permissions across cooperating processes.

The first writable DBF in canonical path order hosts the checksummed undo journal in its `.xs-pending` sidecar. Other registered files have matching sidecars identifying the coordinator and sealed file list. Preparation uses temporary names with a transaction GUID suffix. Independent transactions can publish concurrently in the same directory. The runtime removes the coordinator last.

No startup call is required. Windows readers check for pending work on open and when alerted by a publisher. An idle DBFVFP session may recover even on a read-only open or with durability OFF. Recovery needs write access to restore affected files and remove markers. A busy publisher or insufficient permissions can prevent access. Resolve the cause and retry. For explicit recovery call `DbTransactionManager.RecoverTable(fullDbfPath)` with a marked DBF in an idle session. A verified publishing state restores the previous rows, lengths and indexes. A durable commit decision retains the new state. Avoid native VFP and older X# access until recovery completes.

#### Standalone schema changes

With durability ON and `TXNLEVEL() = 0`, embedded SQL journals persistent DBFVFP `CREATE TABLE`, `ALTER TABLE`, `DROP TABLE` and `SELECT INTO TABLE`. Each statement makes its own decision and leaves the transaction level at zero. Temporary cursors and statements inside explicit transactions retain their existing rules. OFF retains the usual in-process error recovery.

Open affected databases exclusively with write access. A shared or read-only catalog prevents durable publication. Allow space for both generations of the table, full catalog snapshots and any detached destination DBF. Recovery can start from the target DBF path even if the table has been moved or dropped. The runtime records temporary file identities in an exclusive `.xs-preparing` sidecar before filling them.

#### Abandoned preparation

Every idle DBFVFP open checks the requested path for a preparation lease, including shared, exclusive, read-only and durability OFF opens. Before coordinator installation the lease is discoverable at the owner path only. An idle reader can remove abandoned, verified artifacts. Active preparation or failed cleanup allows reads of intact data while no journal is installed. The runtime traces cleanup failures. Conflicting durable publication and explicit `RecoverTable()` report the problem. Once the coordinator is installed the normal mandatory recovery rules apply.

Use `DbTransactionManager.InspectJournalArtifacts(directory)` to list candidate files in one directory without changing them. Each entry has `FileName` and `Description`. The list can include active transactions. Stop writers, preserve all participating directories and run `RecoverTable(fullDbfPath)` on the owner before investigating remaining files. For an interrupted CREATE this can be a missing DBF path. Inspect each participating directory separately.

Older staging files, files left between creation and identity registration, replaced files and damaged leases may require manual inspection. Never delete files solely by name or age. Check backups, identities and the reported error before resuming durable writes. No DBF or index conversion is required.

#### Resolving a failed commit

If END TRANSACTION or a durable schema change fails, inspect LastOutcome in the same data session before retrying any application work. When DecisionPending is true, the runtime could not verify whether a commit completed. Retain the session, correct the storage problem and call the following method.

```xsharp
IF DbTransactionManager.DecisionPending
    VAR outcome := DbTransactionManager.ResolvePendingCommit()
ENDIF
```

The method returns Committed or RolledBack after resolution. If standalone schema restoration is blocked after a confirmed rollback decision, LastOutcome remains RecoveryPending with CleanupPending true and DecisionPending false. Correct the storage problem and call RetryCleanup() in the same session to finish restoration before retrying the statement. It throws if no decision is pending or verification still fails. On errors, recheck LastOutcome, DecisionPending and CleanupPending. A confirmed commit may still require RetryCleanup(). Do not replay a committed operation. ROLLBACK and RollbackAll() cannot override an unresolved decision. After process termination, reopen a marked table in an idle session.

The [journal format](../XSharp.Rdd.Tests/JournalFormat.md) has stable layout baselines for DML 1.0 and DDL 1.1. Both targets replay captured pre-release journals. See [release checks](../XSharp.Rdd.Tests/JournalFormat.md#release-checks) for the compatibility requirements. Recovery of a later minor version requires support for every mandatory feature and record. A different major version requires its own compatible reader. Recover unsupported journals with the originating runtime before switching versions. The journal keeps three checksummed control copies. Recovery requires two matching copies of the latest generation and verifies the sealed entries in order. A lone newer copy blocks recovery even when the two older copies agree. Marker identities must match the transaction. Completed rollback and commit have separate terminal states, so retrying cleanup only removes remaining artifacts.

Replace assignments to DurableRoot with the logical switch and remove RecoverDurableRoot() startup calls. Before upgrading, finish all transactions, recover pending work with the originating runtime and verify that the journal is empty and no pending markers remain. Upgrade participating processes together. Nonempty journals created by the earlier pre-production implementation are incompatible. DBF, FPT and CDX files require no conversion.

If recovery is blocked, stop access, preserve all participating directories including the journal and markers, resolve permissions or sharing issues and retry recovery. Never remove individual markers or copy an active journal onto a different set of files. A checksum or identity failure requires investigation or a consistent offline backup. Make backups with publication stopped and recovery complete.

Unenrolled DML writes, SMB, storage devices that ignore flushes and media corruption require separate protection. AUTOINC reservations remain consumed. Unreachable memo blocks can remain until maintenance. Forced process termination tests exercise recovery, including interrupted recovery. They cannot establish hardware power-loss guarantees.

X# allows concurrent index writers. When the committed CDX root version changes, indexed access and commit rebuild the staged view from the current bag and the staged key changes. A candidate-key collision reports error 1884. The session can roll back after an indexed-access conflict. A conflict at outermost commit cancels that transaction.

### Table removal and companion files

`REMOVE TABLE` without options detaches the table and keeps its files. `REMOVE TABLE ... DELETE` and `DROP TABLE` remove the table and its associated memo and structural index files. **`RECYCLE` also deletes files permanently** on both commands. VFP 9 sends them to the Windows Recycle Bin.

VFP 9 can delete same-named FPT and CDX files even when the DBF has no memo or structural index. X# refuses to remove or replace a persistent table if it cannot establish that those files belong to the existing DBF. This applies to destructive `REMOVE TABLE`, `DROP TABLE`, `CREATE TABLE`, `ALTER TABLE` and `SELECT INTO TABLE`. The check uses DBF header flags and field definitions. Verify any conflicting files and move unrelated files to a safe location before retrying.

If the registered DBF is already missing, destructive removal can clear the registration only when no FPT or CDX remains.

### Schema change recovery

Embedded SQL stages CREATE TABLE and ALTER TABLE replacements beside the original table. DROP TABLE and destructive REMOVE TABLE move the original files to temporary backups before removing the registration. On an in-process failure before commit, the runtime attempts to restore the catalog, original files and suspended work areas. It retries unfinished recovery steps once. A successful rollback reports the original error.

If recovery remains incomplete, an aggregate error includes the original failure, recovery errors and any outstanding backup paths. Stop access to the affected tables. Preserve the DBF, FPT, CDX, database catalog and all related `_SQLBAK*` files before manual repair. Resolve the storage or sharing problem and match each backup to its reported original path. Restore the original sidecars before the DBF and verify the DBC registration, indexes and memo contents before resuming access. Use a known consistent backup if catalog recovery failed. With durability OFF, process termination and power loss require external recovery.

After a successful commit, backup deletion failures are retried once. A persistent failure leaves the command successful and emits a trace warning identifying the backup. These files can contain old data. Secure them and remove them after confirming the change succeeded.

On Windows, DROP TABLE and destructive REMOVE TABLE reserve the DBF and its existing memo and index files before deleting any of them or retiring DBC metadata. A sharing violation during DROP or ALTER reports VFP error 1705. Release competing handles before retrying.

### Transaction verification

Run `RunRuntimeTests.cmd Release` for all four runtime suites. Supply one or more of `Core`, `RDD`, `VFP` and `EmbeddedSQL` to select projects. The SQL command below includes the transferred tests in the other three projects through the `Suite=EmbeddedSQL` trait. Durability runs use `Verification=Durability`.

Run `RunEmbeddedSqlTests.cmd Release --certify --benchmarks` from a Visual Studio Developer Command Prompt on Windows with a local fixed NTFS temporary directory, .NET Framework 4.7 targeting pack, .NET 8 runtime and SDK, and a built repository compiler. Set `XscToolPath` to override the compiler directory. Use `Debug` to check a debug build.

- The default SQL command builds tests, workers and benchmarks with warnings treated as errors and runs the SQL and transferred cases on both targets. The runner compares discovered test names and rejects skips.
- `--certify` adds both directions of mixed-runtime crash recovery and shared access, followed by extended transaction tests on each runtime.
- `--stress` includes extended SQL checks in the stress runs. `--benchmarks` measures durable publication, recovery and batch commit on each target.
- Keep the logs and TRX results under `Artifacts/SqlCertification` with the build under test. Run suites sequentially to avoid competing for worker deadlines.

The embedded SQL suite runs deterministic nested transactions against an in-memory model with 10 seeds and 500 operations per seed. Set `XSHARP_TXN_STRESS=1` for 100 seeds of 5,000 operations, 10,000 transaction cycles, a 100,000-row batch and concurrent writers in two, four and eight processes. The test project builds the worker executable automatically. The `SharedStressTests` group runs two seeds with 100 rows and 25 transactions per writer. With `XSHARP_TXN_STRESS=1`, it runs ten seeds with two writers, two readers, 2,000 rows and 500 transactions per writer. Odd seeds enable the optimizer and even seeds disable it. The workers vary table order and query shape, verify paired revisions and memos during publication, and roll back every fifth change. A fresh exclusive open checks physical rows, candidate keys, duplicate key order and filtered expression indexes. A worker that makes no progress for 60 seconds fails the scenario. The per-seed deadline is two minutes normally and fifteen minutes in extended runs. Worker names encode role, row, seed and transaction count.

Use the benchmark filter `Transaction` to compare single-DBC and multi-DBC workloads.

## X# Release 3.1 runtime compatibility (Release3.1-c83a098725 vs. dev-2e27055b38)

The [reproducible probe harness](../../Tests/RddCompatibilityProbe/README.md) compares runtime assemblies built from `origin/Release3.1` with `dev` on .NET Framework 4.7 and .NET 8. Baseline round trips were exercised in both create/read directions. The added focused fixtures were created by `dev` on .NET 8, then opened or written by both runtime lines on both target frameworks. Results below describe only the tested operations; they are not a guarantee for every RDD API or application schema.

Severity is based on migration feasibility: **High** means no safe migration or workaround is known; **Medium** means a schema or application change, coordinated rollout, or validation of unverified behavior is needed; **Low** means no database migration is needed or the workaround is straightforward. No current row is High because each documented difference has an avoidance or mitigation path.

| Severity | Module / feature | R-3.1 ↔ dev result | Migration guidance |
|---|---|---|---|
| Medium | DBFVFP memo pointer layout | New SQL-created DBFVFP memo fields use VFP's four-byte binary pointer; existing ten-byte fields remain supported by `dev`. R-3.1's `DbfMemoColumn` has a four-byte binary read/write path, but the probe did not test cross-version use of these newly created tables. | No R-3.1 migration is established as necessary; validate the four-byte layout before mixed-version writes. To retain ten-byte fields intentionally, use `DbCreate` with memo length 10. For VFP exchange, create a four-byte replacement and copy records. |
| Medium | DBFVFP DBC CDX tags on long field names | Both runtimes read and seek the `dev`-created DBC tag. R-3.1 throws `ArgumentException` from `CdxTag._getFieldValue` while appending; the subsequent check does not find the expected third row. `dev` append and cross-version read pass. | Do not let R-3.1 write these tables. Check record/index consistency after a failed append, then rebuild the tag or move writers to `dev`. Shorten the indexed field name where possible. |
| Medium | DBFVFP free-table CDX tags on long field names | For a free table with a `UNIQUE long_code_value` tag, `DbUseArea` did not return within five seconds on either runtime line or target framework. The probe could not reach row reads, so this is not a version-specific result. | Avoid relying on this schema until it is checked against an actual application table. Shorten the field name or use DBC metadata, then rebuild and verify the tag. |
| Medium | DBFVFP CHECK metadata | R-3.1 accepts an invalid value. The earlier probe timed out on `dev` in both target frameworks. Focused Debug and Release tests on .NET Framework 4.7 and .NET 8 now reject an invalid direct `FieldPut`, preserve the appended row and its defaults, and allow a valid retry. | Keep application validation for R-3.1 writers. The isolated SQL retry probe covers both targets. No schema conversion is established. |
| Medium | DBFVFP short-name DBC candidate/unique tags | Normal appends and cross-version reads pass. R-3.1 rejects the tested duplicate key. The earlier probe timed out on `dev` in both target frameworks. Focused Debug and Release tests on .NET Framework 4.7 and .NET 8 now reject the duplicate, preserve the appended row and prior fields, and allow a valid retry. | No database-file migration. The isolated SQL retry probe covers both targets. |
| Medium | DBFVFP free-table candidate tags | `dev` treats structural CDX flag `0x04` under `DBFVFP` as a candidate tag matching VFP 9 and rejects duplicates after reopen (`1884`); R-3.1 did not recognize free-table candidate tags after reopen and accepted duplicates. `DBFCDX` retains Comix custom semantics in both lines. | Keep R-3.1 writers off free-table candidate keys, or upgrade all writers to `dev`. Legacy X# `DBFVFP` applications storing Comix custom tags in structural CDXs should switch to `DBFCDX` or move custom tags to a non-structural CDX bag. |
| Medium | DBFVFP nullable integer CDX tags | `dev` found a non-NULL key. R-3.1 threw `IndexOutOfRangeException` when seeking that key in the `dev`-created nullable tag. `DbSeek(NULL)` returned false in both. | Keep R-3.1 readers off nullable-key tags. If R-3.1 must remain, make the indexed field nonnullable after validating the data, then rebuild the tag; otherwise update the reader. |
| Medium | DBFVFP Currency/DateTime CDX tags | The focused cross-version seek probe did not complete cleanly: R-3.1 missed the Currency key in a `dev`-created tag, and the seek did not return within the probe timeout in `dev`. The DateTime seek was inconclusive. | Treat mixed-version Y/T tag seeks as unsafe until checked with the application's schema. Rebuild direct Currency/DateTime tags created by older X# versions with `REINDEX` before relying on them in `dev`. |
| Medium | DBFVFP AUTOINC exhaustion | Normal seeded/stepped writes passed. At the signed 32-bit boundary, R-3.1 inserted a row and wrapped the counter to `Int32.MinValue`; `dev` kept the row count unchanged and did not wrap the exhausted counter. | Before upgrading, find counters near `Int32.MaxValue`. Stop R-3.1 writes before exhaustion, adjust the next value after validating uniqueness, or migrate to a wider key. |
| Medium | DBC RI trigger enforcement | Both runtime lines opened the tested DBC and read its `RIINFO` relation metadata. The probe could not persist the stock insert-trigger property through the public DBC object API, so cross-version trigger enforcement remains unverified. | Do not assume R-3.1 writes are protected by `dev` RI rules. Keep old writers off RI-protected tables until the application's actual VFP-built DBC and trigger are tested. |
| Medium | DBC property memo rewrite | An in-memory field-property change through the public DBC object API did not persist, so this path did not exercise the serializer rewrite. | Avoid editing DBC properties with an older runtime until a real `DbSetProp` or application property-write path is verified. No file migration is established. |
| Medium | RDD read-only error path | The focused append-on-read-only probe timed out with both runtime lines on both target frameworks. This is inconclusive and may reflect the probe's append path. | No migration conclusion. Verify this path with the application's actual RDD calls before relying on error signaling. |
| Low | DBF | Basic record read/write round trips passed in both directions on both target frameworks. | No migration for the tested field types and operations. |
| Low | DBFCDX | Basic indexed and memo round trips passed in both directions. A mixed R-3.1/dev writer run appended 25 rows from each process on both target frameworks; all 52 rows and keys were verified. | No migration for the tested ordinary tags. |
| Low | DBFNTX | Basic read/write, index, and memo round trips passed in both directions on both target frameworks. | No migration for the tested operations. |
| Low | DBFVFP free tables and DBCs without RI metadata | Basic read/write round trips passed in both directions. | No migration when the application does not use the differences below. |
| Low | DBFVFP Varchar values | R-3.1 trims a trailing tab when reading a Varchar value; `dev` preserves it. The stored field remains readable in both. | Normalize trailing tabs if their distinction matters to the application, or update all readers together. |
| Low | DBFVFP long field names without an index | R-3.1 reads and writes by field position, but `FieldName()` returns the truncated physical name while the DBC keeps the logical name. | No file migration for positional access. Update code that compares `FieldName()` or shorten names if older code depends on the returned name. |
| Low | DBFVFP DEFAULT metadata | `dev` writes default values on append. R-3.1 ignores DEFAULT; a `dev` reader sees the missing values after an R-3.1 append. | R-3.1 writers must provide default values explicitly, or upgrade all writers before relying on DBC defaults. No file migration for valid existing rows. |
| Low | DBC relation removal | `dev` rejects dropping a parent table while a child relation references it. R-3.1 allowed the drop. | Remove the child relation before dropping its parent. Do not use R-3.1 to perform this operation if the relation must remain valid. |
| Low | Temporary cursor candidate rollback | The `dev` probe restored the original cursor's candidate constraint after a failed cursor replacement. This is transient cursor state, not a persisted database format. | No database migration. Recreate cursor constraints in code when running on R-3.1 if the application depends on this behavior. |

For DBFVFP databases that use none of the marked differences, the tested baseline paths need no migration. Before enabling mixed-version writes for DEFAULT/CHECK rules, candidate keys, long-name indexes, nullable or Currency/DateTime tags, AUTOINC counters near exhaustion, or RI metadata, validate the actual schema and write workload. The isolated SQL worker checks rejection of a negative CHECK value and a duplicate primary key, then verifies a successful insert and the preserved default on both targets. Direct RDD probes and SQL statements exercise different entry points.

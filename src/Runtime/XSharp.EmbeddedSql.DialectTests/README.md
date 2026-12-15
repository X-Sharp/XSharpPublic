# Embedded SQL in VO, Vulcan, XBaseNet, XBase++ and Harbour

The standard X# headers provide SELECT, INSERT, UPDATE and DELETE. Reference XSharp.Core, XSharp.RT, XSharp.Data, XSharp.Rdd and XSharp.MacroCompiler. Use matching compiler, header and runtime builds. XSharp.VFP is optional.

Open the tables first. SQL uses their work-area aliases and keeps their original drivers. Writes support DBF, DBFNTX, DBFCDX and DBFVFP. Targets must be writable.

```xsharp
FUNCTION ProcessInvoices(minimum AS INT) AS VOID
    USE invoices VIA "DBFCDX" NEW
    USE archive VIA "DBFCDX" NEW
    INSERT INTO invoices (id, amount) VALUES (101, 75)
    UPDATE invoices SET amount = amount + 5 WHERE id = 101
    INSERT INTO archive (id, amount) SELECT id, amount FROM invoices WHERE amount > minimum
    SELECT id, amount FROM archive INTO CURSOR archived
    DELETE FROM invoices WHERE id = 101
    RETURN
```

## Command behavior

- SELECT creates temporary DBFVFP cursors. Use `INTO CURSOR name READWRITE` for a writable cursor or omit the destination to select QUERYRESULT.
- INSERT accepts an optional column list. VALUES expressions compile in the caller's dialect. Use `NIL` for a null value in a nullable field. INSERT SELECT reads the source before appending, including when source and target are the same table.
- UPDATE supports FROM, joins and subqueries. DELETE supports comma-separated sources with an explicit target. For example, `DELETE i FROM invoices i, archive a WHERE i.id = a.id`.
- `RuntimeState.Tally` reports the number of rows selected, inserted by SELECT, updated or deleted. INSERT VALUES preserves the previous count.
- SQL acquires missing record locks on shared tables and releases its own locks. Existing caller locks remain in place. If a later row fails, earlier writes can remain in the table.
- SQL uses `Set.SqlAnsi` for comparisons. The host dialect retains its own SET ANSI command. Macro expressions use the functions available in the application.

Automatic table opening, DBC name resolution, array and persistent table destinations, INSERT FROM ARRAY, NAME or MEMVAR, schema commands and transaction commands remain FoxPro features.

## Compiler settings

When using a compiler built from this repository alongside an older X# installation, set `INCLUDE` to search `src\Common` first. Installed headers take precedence over embedded defaults.

Enable `/memvar+` to reference locals and parameters inside SQL text, including parenthesized aliases. For Vulcan projects set `<CommandLineOption>/memvar+</CommandLineOption>` because the MSBuild task skips the MemVar property for this dialect.

With `/memvar+`, any method marked with `NeedsAccessToLocals` can read caller locals and parameters by name. This includes `MemVarGet()` and `MemVarPut()`. Only `NeedsAccessToLocals(TRUE)` writes changes back to the caller. A local takes precedence over a memory variable of the same name.

Existing `#include "EmbeddedSql.xh"` directives remain valid. Procedural database commands take precedence over the shared SQL rules. Use `CustomDefs.xh` or later UDCs to override them. Projects using `/nostddefs` can include the SQL header explicitly.

## Running the tests

Run `dotnet test -c Release -p:SqlDialect=VO`. Repeat with Vulcan, XBaseNet, XPP and Harbour. The test project intentionally has no XSharp.VFP reference.

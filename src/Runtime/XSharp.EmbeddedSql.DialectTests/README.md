# Embedded SELECT in other dialects

VO, Vulcan, XBaseNet, XBase++ and Harbour programs can include `EmbeddedSql.xh` after the standard definitions. Reference XSharp.Core, XSharp.RT, XSharp.Data, XSharp.Rdd and XSharp.MacroCompiler. Use the matching X# compiler and enable `/memvar+` for references to locals and parameters inside SQL text. For Vulcan projects set `<CommandLineOption>/memvar+</CommandLineOption>` because the MSBuild task skips the MemVar property for this dialect.

```xsharp
#include "EmbeddedSql.xh"

FUNCTION ShowInvoices(minimum AS INT) AS VOID
    USE invoices VIA "DBFCDX" NEW
    SELECT id, amount FROM invoices WHERE amount > minimum INTO CURSOR outstanding
    RETURN
```

With `/memvar+`, any method marked with `NeedsAccessToLocals` can read caller locals and parameters by name. This includes `MemVarGet()` and `MemVarPut()`. Only `NeedsAccessToLocals(TRUE)` writes changes back to the caller. A local takes precedence over a memory variable of the same name.

Open the source work areas before running the query. SELECT keeps their drivers and creates temporary DBFVFP result cursors. Use `INTO CURSOR name READWRITE` for a writable cursor or omit the destination to select QUERYRESULT. Read the result count from `RuntimeState.Tally`.

SQL uses `Set.SqlAnsi` for comparisons. The host dialect retains its own SET ANSI command. Macro expressions use the functions available in the application. FoxPro-specific library functions may be unavailable. Array and persistent table destinations, schema changes, and SQL writes remain FoxPro features.

Run this project with `dotnet test -c Release -p:SqlDialect=VO`. Repeat with Vulcan, XBaseNet, XPP and Harbour. The test project intentionally has no XSharp.VFP reference.

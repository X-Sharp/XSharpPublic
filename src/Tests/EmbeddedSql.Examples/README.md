# Embedded SQL sales walkthrough

Choose [VO](VO/README.md) for DBFCDX free tables or [FoxPro](VFP/README.md) for a database container, views and transactions. Both projects run the same coffee shop demo and sales reports.

## Build and run

Open [Runtime.slnx](../../Runtime.slnx) in Visual Studio and set `XSqlExample.VO` or `XSqlExample.VFP` as the startup project. The [shared project](Shared/XSqlExample.Shared.shproj) contains the [SQL examples](Shared/Examples) and [common code](Shared/Common). Both apps import [the shared source list](Shared/XSqlExample.Shared.projitems) and [the build settings](EmbeddedSql.Examples.props).

For the command line, use Visual Studio Developer PowerShell with X# build targets, the .NET Framework 4.7 targeting pack, .NET 8 and a built repository compiler. Run these commands from the repository root. Set `$dialect` to `"VFP"` for FoxPro and adjust `$compiler` if you built X# elsewhere.

```powershell
$dialect = "VO"
$project = "src\Tests\EmbeddedSql.Examples\$dialect"
$app = "XSqlExample.$dialect"
$compiler = "$PWD\Artifacts\bin\xsc\Release\net472"
msbuild "$project\$app.xsproj" /restore /p:Configuration=Release /p:XscToolPath="$compiler"

$dll = "$project\bin\Release\net8.0\$app.dll"
dotnet $dll
```

The build produces both targets. The last command opens the .NET 8 menu. To run every topic on .NET Framework 4.7 and keep the data, use the same PowerShell session.

```powershell
& "$project\bin\Release\net47\$app.exe" --all --diagnostics --keep
```

## Five-minute coffee shop demo

In [Demo.prg](Shared/Examples/Demo.prg), `CoffeeShopDemo()` creates four tables and runs five queries. To skip the full sales walkthrough, run the following command after building.

```powershell
dotnet $dll --demo
```

Each run uses a fresh temporary folder. Add `--keep` after `--demo` to inspect the DBF files. Prices in this demo are whole dollars.

The `dayorders` table records the date and waiter for each of eight tickets over two days. The `sales` table holds eleven drink lines. A four-table join looks up names in `waiters` and prices in `drinks`. The next reports reuse the ticket details to count distinct tickets per waiter and find each day's highest revenue, including ties.

Try these edits one at a time. Rebuild and rerun the demo after each change.

1. Change `maxPrice` from 3 to 4. Latte joins the affordable drinks.
2. Change the last `LEFT JOIN` to `INNER JOIN`. Cocoa disappears because it has no sales.
3. Replace `COUNT(DISTINCT ticket)` with `COUNT(*)`. Nikos now shows three lines for June 1 even though he served only two tickets.
4. Add `INSERT INTO sales VALUES (106, 4, 1)` below the other inserts. One Cocoa takes Irwin from $9 to $14 on June 2, ahead of Chris and Fabrice at $10 each.

## Choose an example

Launch either project without arguments to follow a year of sales at an office supplier. Enter a number and press Enter to run a topic. The menu returns after each choice. Enter `A` to run everything or `0` to exit. End-of-input also exits.

| Choice | Source | What to look for |
| --- | --- | --- |
| 1 | Schema in [VO](VO/Examples/Schema.prg) or [FoxPro](VFP/Examples/Schema.prg) | Create, alter and drop tables and cursors |
| 2 | [Inserts](Shared/Examples/Inserts.prg) | VALUES, ARRAY, NAME, MEMVAR, INSERT SELECT and affected row counts |
| 3 | [Destinations](Shared/Examples/Destinations.prg) | QUERY, array reuse on empty results and the saved reorder table |
| 4 | [Queries](Shared/Examples/Queries.prg) | Local variables, dynamic aliases, a self-join and an IN subquery |
| 5 | [Updates](Shared/Examples/Updates.prg) | Stock adjustments on a writable copy and two DELETE forms |
| 6 | [Indexed queries](Shared/Examples/IndexedQueries.prg) | Indexed ranges, ordered TOP and direct counts |
| 7 | [Aggregates](Shared/Examples/Aggregates.prg) | Annual totals, monthly order averages and TOP ties |
| 8 | [Joins](Shared/Examples/Joins.prg) | City leaders and balances including orders with no payment |
| 9 | [Subqueries](Shared/Examples/Subqueries.prg) | Correlated category averages and products with no sales |
| 10 | [Set operations](Shared/Examples/SetOperations.prg) | Unique customers with UNION and all events with UNION ALL |
| 11 | [Optimizer comparison](Shared/Common/Reports.prg) | Run all eleven reports with optimizations enabled and disabled |
| 12 | [Temporary indexes](Shared/Examples/TemporaryIndexes.prg) | Compare a range join and a correlated lookup with temporary indexes on and off |
| 13 (VFP) | [FoxPro database](VFP/Examples/Database.prg) | Views, commit and rollback |
| 14 (VFP) | [Table buffering](VFP/Examples/Buffering.prg) | Compare pending and stored stock, submit a batch and revert a correction |

For example, enter `9` to see products priced above their category average, followed by products with no sales.

```text
Unsold products
PRODID  ITEM
------  ------------
    97  Lamp 97
    98  Chair 98
    99  Shelf 99
   100  Notebook 100
4 rows returned.
```

[Display.prg](Shared/Common/Display.prg) shows up to 15 rows and the total count. Amounts are cents, dates use YYYY-MM-DD and missing values appear as `NULL`. The optimizer comparison checks all rows, even when a preview shows only the first 15.

## Run options

- `--orders N` sets the number of orders. Each order generates three order lines.
- `--products N` sets the number of products. The last four are reserved for the unsold products example.
- `--all` runs every topic once without prompting. A failed check exits with code 1.
- `--diagnostics` includes strategy counters in both comparisons.
- `--keep` retains the generated files and prints their directory on exit.

Combine these options as needed. Each launch creates one fresh database for the session. Repeating topic 3 creates `reorder.dbf`, `reorder2.dbf` and so on. By default the application removes the session directory on exit.

[Runner.prg](Shared/Common/Runner.prg) handles setup and cleanup. [Menu.prg](Shared/Common/Menu.prg) maps each choice to the functions it runs.

## Test with more rows

Edit `SalesOrderCount` and `SalesProductCount` at the top of [SalesData.prg](Shared/Common/SalesData.prg) to change the defaults for both projects. To override either value for one run, use the command line.

```powershell
dotnet $dll --orders 50000 --products 250
```

These settings generate 50,000 orders, 150,000 order lines, 40,000 payments, 250 products and 500 customers. Choose topic 11 to compare the optimizer on this data. Monthly sales, city leaders and unpaid balances still use the first 120 orders. The coffee shop demo (`--demo`) keeps its own small dataset.

Use at least 120 orders and 40 products so the sample and the full pricing cycle are available. Large product counts can make the self-join and unoptimized category comparison slow.

## Compare temporary indexes

Choose **12** in either project. To run just this comparison from PowerShell, pipe the menu choice and then `0` to exit.

```powershell
12, 0 | dotnet $dll
```

[TemporaryIndexes.prg](Shared/Examples/TemporaryIndexes.prg) sums each order into an unindexed `invoices` cursor before timing begins. Both queries look up invoice amounts in 64 ten-dollar bands. Each band includes its lower bound and excludes its upper bound.

- **Orders by value band** uses a `LEFT JOIN` to count invoices in each band, including bands with zero orders.
- **Empty value bands** uses a correlated `NOT EXISTS` to list only those empty bands. Without an index, proving a band is empty can require scanning every invoice.

The optimizer stays on. Only `RuntimeState.SqlOptimizeTemporaryIndexes` changes. Each timed statement includes the cost of building its own index. Look for `TemporaryIndexBuilds=1` and `TemporaryIndexProbes=64` in the enabled run. The disabled run normally shows `No tracked changes`. Add `--diagnostics` for the other strategy counters. The runtime can decline to build an index, and timings vary.

The comparison checks the schema and every ordered value in both modes. With the default data, the first query returns 64 bands and the second returns 24 empty bands. An independent count of distinct invoice buckets checks the second result.

## Check the data

[SalesData.prg](Shared/Common/SalesData.prg) generates the same data for both projects. By default, 500 customers link to 5,000 orders through `custid`. Each order has three of the 15,000 order lines. Lines link to 100 products by `prodid`. The 4,000 payments link to orders by `orderid`. Amounts are cents. A line contributes `qty * price - discount`.

The generator calculates expected totals and report counts before the timed queries. With the default sizes, the annual checks expect 104,795,300 cents invoiced and 56,058,875 received. The balance report includes 56 unpaid or partially paid orders. The full-year TOP 5 returns ten products because six share fifth place. The two dialects can display different precision for averages because their source fields use different numeric types.

## Interpret the comparison

Both comparisons calculate **Speedup** by dividing the disabled time by the enabled time before rounding. A speedup of `2.00x` means the enabled run took half as long. Values below `1.00x` indicate a slowdown. If the enabled time is zero, the column shows `N/A`.

[Comparison.prg](Shared/Common/Comparison.prg) warms up each mode, times one report and checks the expected row count, column definitions and ordered values. Use topics 6 through 10 to inspect the corresponding results. Times vary with machine load and caching.

The switch `XSharp.VFP.EmbeddedSql.DisableOptimizations` applies to both dialects. Both runs keep the same indexes. The December report can use the date tag to find 425 candidates and then check the unindexed status to return 85 orders. Look for `BoundedRangeScans` and `PartialBitmapPlans`. Compare that with `RangeCountPlans` for the order count and `HashJoins` for monthly sales.

[Diagnostics.prg](Shared/Common/Diagnostics.prg) reads selected internal counters by reflection. Deltas include nested statements. An unchanged counter alone cannot prove a particular execution plan. The counters may change between runtime versions.

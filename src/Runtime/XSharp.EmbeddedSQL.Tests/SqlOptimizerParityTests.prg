USING System
USING XSharp.TestSupport
USING Xunit
USING Check := Xunit.Assert

#include "FoxProSql.xh"

BEGIN NAMESPACE XSharp.EmbeddedSQL.Tests
    PUBLIC CLASS SqlOptimizerParityTests
        PRIVATE STATIC METHOD VerifyRows(sql AS STRING, expected AS INT) AS VOID
            __SqlSelect(sql + " INTO CURSOR op_out")
            VerifyTable((DWORD)expected, sql, TRUE)
            RETURN

        PRIVATE STATIC METHOD WithOptimizer(disabled AS LOGIC, optimize AS LOGIC, work AS Action) AS VOID
            RunInEmbeddedSqlScope({ =>
                VAR saved := RuntimeState.Optimize
                TRY
                    SET DELETED OFF
                    RuntimeState.Optimize := optimize
                    work()
                FINALLY
                    RuntimeState.Optimize := saved
                END TRY
            }, disabled)
            RETURN

        [Theory, InlineData(FALSE, CollationMode.Ordinal), InlineData(FALSE, CollationMode.Windows), ;
            InlineData(FALSE, CollationMode.Unicode), InlineData(TRUE, CollationMode.Ordinal)];
        PUBLIC METHOD LikeCandidates(disabled AS LOGIC, mode AS CollationMode) AS VOID
            WithOptimizer(disabled, TRUE, { =>
                VAR saved := RuntimeState.CollationMode
                TRY
                    RuntimeState.CollationMode := mode
                    CREATE CURSOR op_like (id I, txt C(6))
                    INSERT INTO op_like VALUES (1, "AB")
                    INSERT INTO op_like VALUES (2, "abc")
                    INSERT INTO op_like VALUES (3, "ABC")
                    INDEX ON txt TAG bytxt
                    INDEX ON id TAG byid
                    SET ORDER TO 0
                    VAR seeks := QueryOptimizerDiagnostic("LikePrefixSeeks")
                    VAR sql := "SELECT id FROM op_like WHERE txt LIKE 'A%'"
                    __SqlSelect(sql + " ORDER BY id INTO CURSOR op_out")
                    VerifyTable(2, sql, TRUE, {{1}, {3}})
                    Check.Equal(!disabled .AND. mode == CollationMode.Ordinal, QueryOptimizerDiagnostic("LikePrefixSeeks") > seeks)
                    VerifyRows(sql + " AND id >= 3", 1)
                    VerifyRows("SELECT id FROM op_like WHERE id = 1 OR txt LIKE 'ABC%'", 2)
                    VerifyRows("SELECT id FROM op_like WHERE txt LIKE 'a%'", 1)
                    __SqlUpdate("UPDATE op_like SET id=id+10 WHERE txt LIKE 'A%'")
                    Check.Equal(2, (INT)_TALLY)
                    __SqlSelect("SELECT id FROM op_like ORDER BY id INTO CURSOR op_out")
                    VerifyTable(3, sql, TRUE, {{2}, {11}, {13}})
                FINALLY
                    RuntimeState.CollationMode := saved
                END TRY
            })
            RETURN

        [Theory, InlineData(FALSE, TRUE, TRUE), InlineData(TRUE, TRUE, TRUE), InlineData(FALSE, TRUE, FALSE), ;
            InlineData(FALSE, FALSE, FALSE), InlineData(FALSE, FALSE, TRUE)];
        PUBLIC METHOD BitmapGuards(disabled AS LOGIC, memoryAlias AS LOGIC, optimize AS LOGIC) AS VOID
            WithOptimizer(disabled, optimize, { =>
                VAR source := IIF(memoryAlias, "m", "op_rows")
                CREATE CURSOR (source) (id I)
                FOR VAR n := 1 TO 8
                    DbAppend()
                    FieldPut(1, IIF(n <= 4, 77, 78))
                NEXT
                INDEX ON id TAG byid
                SET ORDER TO 0
                DbGoTo(3)
                PRIVATE id := 77
                // A physical M->id reads the memory variable on all eight rows.
                VAR seeks := QueryOptimizerIndexSeekCount()
                VAR negated := SqlOptimizationCount("NegatedBitmapPlans")
                VAR indexedOr := SqlOptimizationCount("IndexedOrPlans")
                VAR ordered := SqlOptimizationCount("IndexOrderedTopPlans")
                VAR fromClause := " p.id FROM " + source + " p"
                VAR prefix := "SELECT" + fromClause + " WHERE "
                VerifyRows(prefix + "NOT (p.id = 77)", IIF(memoryAlias, 0, 4))
                VerifyRows(prefix + "NOT (78 = p.id)", IIF(memoryAlias, 8, 4))
                VerifyRows(prefix + "p.id = 78 OR ABS(p.id) = 80", IIF(memoryAlias, 0, 4))
                VerifyRows(prefix + "78 = p.id OR ABS(p.id) = 80", IIF(memoryAlias, 0, 4))
                VerifyRows(prefix + "(ABS(p.id) + 1) = 78", IIF(memoryAlias, 8, 4))
                VerifyRows(prefix + "p.id = 77 OR p.id = 79", IIF(memoryAlias, 8, 4))
                VerifyRows(prefix + "p.id >= 78 ORDER BY p.id", IIF(memoryAlias, 0, 4))
                VerifyRows("SELECT TOP 1" + fromClause + " ORDER BY p.id DESC", IIF(memoryAlias, 8, 4))
                VAR enabled := optimize .AND. !memoryAlias .AND. !disabled
                Check.Equal(enabled, QueryOptimizerIndexSeekCount() > seeks)
                Check.Equal(enabled, SqlOptimizationCount("NegatedBitmapPlans") > negated)
                Check.Equal(enabled, SqlOptimizationCount("IndexedOrPlans") > indexedOr)
                Check.Equal(enabled, SqlOptimizationCount("IndexOrderedTopPlans") > ordered)
                DbSelectArea(source)
                Check.Equal(3, (INT)RecNo())
                Check.Equal(0, (INT)IndexOrd())
            })
            RETURN

        [Theory, InlineData(FALSE, TRUE), InlineData(TRUE, TRUE), InlineData(FALSE, FALSE), InlineData(TRUE, FALSE)];
        PUBLIC METHOD WriteCandidates(disabled AS LOGIC, memoryAlias AS LOGIC) AS VOID
            WithOptimizer(disabled, TRUE, { =>
                VAR source := IIF(memoryAlias, "m", "op_rows")
                CREATE CURSOR (source) (id I, hit I)
                FOR VAR key := 77 TO 78
                    DbAppend()
                    FieldPut(1, key)
                NEXT
                INDEX ON id TAG byid
                SET ORDER TO 0
                PRIVATE id := 77
                VAR expected := IIF(memoryAlias, 2, 1)
                VAR seeks := QueryOptimizerIndexSeekCount()
                __SqlUpdate("UPDATE " + source + " SET hit=1 WHERE id=77")
                Check.Equal(expected, (INT)_TALLY)
                __SqlDelete("DELETE FROM " + source + " WHERE id=77")
                Check.Equal(expected, (INT)_TALLY)
                Check.Equal(!disabled .AND. !memoryAlias, QueryOptimizerIndexSeekCount() > seeks)
                DbSelectArea(source)
                FOR VAR row := 1 TO 2
                    DbGoTo(row)
                    Check.Equal(IIF(row <= expected, 1, 0), (INT)FieldGet(2))
                    Check.Equal(row <= expected, Deleted())
                NEXT
            })
            RETURN

        [Theory, InlineData(FALSE, FALSE, TRUE), InlineData(FALSE, TRUE, TRUE), InlineData(TRUE, TRUE, TRUE), ;
            InlineData(FALSE, TRUE, FALSE)];
        PUBLIC METHOD MemoryAliasKeys(disabled AS LOGIC, indexed AS LOGIC, optimize AS LOGIC) AS VOID
            WithOptimizer(disabled, optimize, { =>
                CREATE CURSOR op_parent (id I)
                INSERT INTO op_parent VALUES (77)
                INSERT INTO op_parent VALUES (78)
                CREATE CURSOR m (id I)
                // Exceed the small join threshold. Every physical key differs from the variable.
                FOR VAR n := 1 TO 20
                    DbAppend()
                    FieldPut(1, 78)
                NEXT
                IF indexed
                    INDEX ON id TAG byid
                    SET ORDER TO 0
                ENDIF
                PRIVATE id := 77
                VAR sql := "SELECT p.id, COUNT(*) AS hits FROM op_parent p JOIN m c ON p.id = c.id GROUP BY p.id"
                __SqlSelect(sql + " INTO CURSOR op_out")
                VerifyTable(1, sql, TRUE, {{77,20}})
                sql := "SELECT p.id, COUNT(*) AS hits FROM m c JOIN op_parent p ON c.id = p.id GROUP BY p.id"
                __SqlSelect(sql + " INTO CURSOR op_out")
                VerifyTable(1, sql, TRUE, {{77,20}})
                VAR source := " FROM m c WHERE c.id = p.id)"
                sql := "SELECT p.id, (SELECT COUNT(*)" + source + " AS hits, EXISTS (SELECT c.id" + source + ;
                    " AS foundrow, p.id IN (SELECT c.id" + source + " AS present FROM op_parent p ORDER BY 1"
                __SqlSelect(sql + " INTO CURSOR op_out")
                VerifyTable(2, sql, TRUE, {{77,20,TRUE,TRUE}, {78,0,FALSE,FALSE}})
            })
            RETURN

        [Theory, InlineData(FALSE, TRUE), InlineData(TRUE, TRUE), InlineData(FALSE, FALSE)];
        PUBLIC METHOD MixedCaseCorrelation(disabled AS LOGIC, optimize AS LOGIC) AS VOID
            WithOptimizer(disabled, optimize, { =>
                CREATE CURSOR op_self (id I)
                INSERT INTO op_self VALUES (1)
                INSERT INTO op_self VALUES (2)
                INSERT INTO op_self VALUES (3)
                DbGoTo(2)
                VAR count := RuntimeState.Workareas:OpenAliases:Count
                VAR scalar := SqlOptimizationCount("InMemoryScalarExecutions")
                VAR existsPlans := SqlOptimizationCount("InMemoryExistsExecutions")
                VAR lists := SqlOptimizationCount("InMemoryValueListExecutions")
                // Inequalities require independent outer and inner record positions.
                VAR sql := "SELECT p.id, (SELECT COUNT(*) FROM OP_SELF c WHERE c.id < p.id) AS fewer, " + ;
                    "EXISTS (SELECT c.id FROM Op_Self c WHERE p.id < c.id) AS later, " + ;
                    "1 IN (SELECT c.id FROM OP_self c WHERE c.id < p.id) AS prior FROM op_self p ORDER BY 1"
                __SqlSelect(sql + " INTO CURSOR op_out")
                VerifyTable(3, sql, TRUE, {{1,0,TRUE,FALSE}, {2,1,TRUE,TRUE}, {3,2,FALSE,TRUE}})
                VerifySqlOptimization("InMemoryScalarExecutions", scalar)
                VerifySqlOptimization("InMemoryExistsExecutions", existsPlans)
                VerifySqlOptimization("InMemoryValueListExecutions", lists)
                Check.Equal(count, RuntimeState.Workareas:OpenAliases:Count)
                DbSelectArea("op_self")
                Check.Equal(2, (INT)RecNo())
            })
            RETURN

        [Theory, InlineData(FALSE, TRUE), InlineData(TRUE, TRUE), InlineData(FALSE, FALSE), InlineData(TRUE, FALSE)];
        PUBLIC METHOD CurrencyComparison(disabled AS LOGIC, currencyFirst AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR op_outer (id I)
                INSERT INTO op_outer VALUES (1)
                CREATE CURSOR op_price (id I, price Y, amount B)
                INSERT INTO op_price VALUES (1, $1.00, 1.0)
                INSERT INTO op_price VALUES (2, $1.00, 1.0)
                INSERT INTO op_price VALUES (3, $1.00, 1.0)
                DbGoTo(3)
                FieldPut(3, Math.Pow(10.0, 35.0))
                INDEX ON id TAG byid
                SET ORDER TO 0
                DbGoTo(1)
                VAR predicate := IIF(currencyFirst, "price = amount", "amount = price")
                VAR sql := "SELECT id FROM op_price WHERE " + predicate
                VAR filtered := sql + " AND id = 1"
                VAR existsSql := "SELECT id FROM op_outer WHERE EXISTS (" + sql + ")"
                VAR scalar := "SELECT id FROM op_outer WHERE id = (" + sql + ")"
                IF currencyFirst
                    // A later filter or an early match must not hide row 3's overflow.
                    FOREACH VAR query IN <STRING>{filtered, existsSql, scalar}
                        Check.ThrowsAny<OverflowException>({ => __SqlSelect(query + " INTO CURSOR op_out") })
                        Check.False(Used("op_out"))
                        Check.Equal(1, (INT)RecNo())
                    NEXT
                ELSE
                    // The reverse comparison converts to Double and reaches the cardinality check.
                    VerifyRows(filtered, 1)
                    VerifyRows(existsSql, 1)
                    VAR failure := Check.ThrowsAny<Error>({ => __SqlSelect(scalar + " INTO CURSOR op_scalar") })
                    Check.Contains("more than one record", failure:Message)
                    Check.False(Used("op_scalar"))
                ENDIF
                __SqlSelect("SELECT id FROM op_price WHERE id = 1 AND " + predicate + " INTO CURSOR op_out")
                VerifyTable(1, "The leading filter guards the conversion", TRUE, {{1}})
            }, disabled)
            RETURN
    END CLASS
END NAMESPACE

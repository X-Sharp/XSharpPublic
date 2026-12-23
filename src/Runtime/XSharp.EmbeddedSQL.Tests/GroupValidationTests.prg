USING System
USING XSharp.TestSupport
USING XSharp.VFP
USING Xunit
USING Check := Xunit.Assert

#include "FoxProSql.xh"

BEGIN NAMESPACE XSharp.EmbeddedSQL.Tests
    PUBLIC CLASS GroupValidationTests
        [Theory, InlineData(TRUE, TRUE), InlineData(TRUE, FALSE), InlineData(FALSE, TRUE), InlineData(FALSE, FALSE)];
        PUBLIC METHOD PreserveTarget(disabled AS LOGIC, replaceSource AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR gv_src (id I, grp I)
                IF !replaceSource
                    CREATE CURSOR gv_out (marker I)
                    INSERT INTO gv_out VALUES (77)
                ENDIF
                VAR target := Alias()
                VAR areas := RuntimeState.Workareas
                VAR original := areas:CurrentWorkarea
                VAR area := original:Area
                CREATE CURSOR gv_caller (id I)
                VAR caller := areas:CurrentWorkarea
                VAR count := areas:OpenAliases:Count
                LOCAL reject := { body, expected =>
                    VAR sql := "SELECT " + body + " INTO CURSOR " + target
                    VAR rows := original:RecCount
                    _TALLY := 5
                    RuntimeState.Tally := 9
                    VAR failure := Check.ThrowsAny<Error>({ => __SqlSelect(sql) })
                    Check.Contains(expected, failure:Message)
                    Check.Same(original, areas:GetRDD(area))
                    Check.Equal(area, areas:FindAlias(target))
                    Check.Equal(rows, original:RecCount)
                    IF rows > 0
                        Check.Equal(77, (INT)original:GetValue(1))
                    ENDIF
                    Check.Same(caller, areas:CurrentWorkarea)
                    Check.Equal(count, areas:OpenAliases:Count)
                    Check.Equal(5, (INT)_TALLY)
                    Check.Equal(9, (INT)RuntimeState.Tally)
                } AS Action<STRING,STRING>
                FOR VAR pass := 1 TO 2
                    IF pass == 2
                        INSERT INTO gv_src VALUES (77, 1)
                    ENDIF
                    reject("id, COUNT(*) AS hits FROM gv_src WHERE SqlDynamicThrowUdf(id) > 0 GROUP BY grp", "GROUP BY")
                    reject("grp FROM gv_src GROUP BY grp HAVING id > 0", "GROUP BY")
                    reject("grp FROM gv_src GROUP BY grp ORDER BY id", "GROUP BY")
                    reject("grp FROM gv_src GROUP BY grp ORDER BY 2", "ORDER BY ordinal")
                    reject("COUNT(*) AS hits FROM gv_src ORDER BY 2", "ORDER BY ordinal")
                    reject("TOP 0 COUNT(*) AS hits FROM gv_src ORDER BY 2", "TOP value")
                NEXT
            }, disabled)
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD RetryAfterHavingFailure(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR gv_src (id I)
                INSERT INTO gv_src VALUES (1)
                CREATE CURSOR gv_out (marker I)
                INSERT INTO gv_out VALUES (77)
                SELECT gv_src
                VAR caller := RuntimeState.Workareas:CurrentWorkarea
                VAR sql := "SELECT id, COUNT(*) AS hits FROM gv_src GROUP BY id " + ;
                    "HAVING id = 2 OR SqlDynamicThrowUdf(id) > 0 INTO CURSOR gv_out"
                VAR query := FoxEmbeddedSQL.ParseSqlSelect(sql)
                VAR failure := Check.ThrowsAny<Error>({ => FoxEmbeddedSQL.ExecuteSelect(query) })
                Check.Contains("Dynamic UDF error", failure:Message)
                Check.False(Used("gv_out"))
                Check.Same(caller, RuntimeState.Workareas:CurrentWorkarea)
                Check.Equal(1, RuntimeState.Workareas:OpenAliases:Count)
                REPLACE id WITH 2
                FoxEmbeddedSQL.ExecuteSelect(query)
                VerifyTable(1, sql, TRUE, {{2,1}})
            }, disabled)
            RETURN
    END CLASS
END NAMESPACE

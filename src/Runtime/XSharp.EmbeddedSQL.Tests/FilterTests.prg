USING System
USING XSharp.TestSupport
USING Xunit
USING Check := Xunit.Assert

#include "FoxProSql.xh"

BEGIN NAMESPACE XSharp.EmbeddedSQL.Tests
    PUBLIC CLASS FilterTests
        PRIVATE STATIC METHOD WithRows(disabled AS LOGIC, work AS Action) AS VOID
            RunInEmbeddedSqlScope({ =>
                SET DELETED OFF
                CREATE CURSOR flt_rows (Id I, Grp I)
                INSERT INTO flt_rows VALUES (1, 1)
                INSERT INTO flt_rows VALUES (2, 2)
                INSERT INTO flt_rows VALUES (3, 1)
                INSERT INTO flt_rows VALUES (4, 2)
                INSERT INTO flt_rows VALUES (5, 3)
                INDEX ON Id TAG byid
                OrdSetFocus(0)
                DbSetFilter("Id = 2 .OR. Id = 4")
                DbGoTo(3)
                work()
            }, disabled)
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD VisibilityAndPosition(disabled AS LOGIC) AS VOID
            WithRows(disabled, { =>
                DbDelete()
                SELECT Id FROM flt_rows WHERE Id IN (1, 3, 5) INTO CURSOR flt_out
                VerifyTable(3, "Indexed candidates include hidden and deleted rows", TRUE, {{1}, {3}, {5}})
                DbSelectArea("flt_rows")
                Check.Equal(3, (INT)RecNo())
                SET DELETED ON
                DbGoTop()
                DbSkip(-1)
                Check.True(Bof())
                VAR saved := RecNo()
                SELECT Id FROM flt_rows WHERE Id IN (1, 3, 5) INTO CURSOR flt_out
                VerifyTable(2, "SET DELETED still applies", TRUE, {{1}, {5}})
                DbSelectArea("flt_rows")
                Check.True(Bof())
                Check.Equal(saved, RecNo())
                DbGoTo(0)
                SELECT Grp, COUNT(*) FROM flt_rows GROUP BY Grp ORDER BY Grp INTO CURSOR flt_out
                VerifyTable(3, "Grouped scan", TRUE, {{1,1}, {2,2}, {3,1}})
                SELECT DISTINCT Grp FROM flt_rows ORDER BY Grp INTO CURSOR flt_out
                VerifyTable(3, "Distinct values", TRUE, {{1}, {2}, {3}})
                SELECT TOP 2 Id FROM flt_rows ORDER BY Id DESC INTO CURSOR flt_out
                VerifyTable(2, "Ordered limit", TRUE, {{5}, {4}})
                SELECT d.Id FROM (SELECT Id FROM flt_rows WHERE Id <= 3) d ;
                    UNION ALL SELECT Id FROM flt_rows WHERE Id > 3 INTO CURSOR flt_out
                VerifyTable(4, "Derived and UNION sources", TRUE, {{1}, {2}, {4}, {5}})
                DbSelectArea("flt_rows")
                Check.True(Eof())
                Check.Equal("Id = 2 .OR. Id = 4", DbFilter())
                DbGoTop()
                Check.Equal(2, (INT)RecNo())
            })
            RETURN

        PRIVATE STATIC METHOD OpaqueFilter(blocked AS LOGIC) AS LOGIC
            IF blocked
                THROW InvalidOperationException{"SQL evaluated a work-area filter"}
            ENDIF
            RETURN (INT)FieldGet(1) == 5

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD DuplicateSourcesAndFailure(disabled AS LOGIC) AS VOID
            WithRows(disabled, { =>
                // The text intentionally differs from the closure.
                VAR blocked := TRUE
                LOCAL predicate := {|| OpaqueFilter(blocked) } AS CODEBLOCK
                DbSetFilter(predicate, "flt_rows->Id = 2")
                SELECT a.Id FROM flt_rows a JOIN flt_rows b ON b.Id = a.Id + 1 ORDER BY a.Id INTO CURSOR flt_out
                VerifyTable(4, "Both join aliases ignore the filter", TRUE, {{1}, {2}, {3}, {4}})
                SELECT a.Id, (SELECT COUNT(*) FROM flt_rows b WHERE b.Grp = a.Grp) AS Hits ;
                    FROM flt_rows a WHERE EXISTS (SELECT 1 FROM flt_rows c WHERE c.Id > a.Id) ;
                    ORDER BY a.Id INTO CURSOR flt_out
                VerifyTable(4, "Correlated readers", TRUE, {{1,2}, {2,2}, {3,2}, {4,2}})
                DbSelectArea("flt_rows")
                VAR failure := Check.ThrowsAny<Error>({ =>
                    SELECT (SELECT b.Id FROM flt_rows b WHERE b.Grp = a.Grp) AS Hit ;
                        FROM flt_rows a WHERE a.Id = 2 INTO CURSOR flt_out
                })
                Check.Contains("more than one record", failure:Message)
                Check.False(Used("flt_out"))
                Check.Equal(1, RuntimeState.DataSession:OpenAliases:Count)
                Check.Equal(3, (INT)RecNo())
                Check.Equal("flt_rows->Id = 2", DbFilter())
                blocked := FALSE
                DbGoTop()
                Check.Equal(5, (INT)RecNo())
            })
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD Boundaries(disabled AS LOGIC) AS VOID
            WithRows(disabled, { =>
                DbGoTo(0)
                LOCAL predicate := {|| OpaqueFilter(TRUE) } AS CODEBLOCK
                DbSetFilter(predicate, "flt_rows->Id = 2")
                SELECT Id FROM flt_rows WHERE Id < 3 INTO CURSOR flt_out
                VerifyTable(2, "EOF with an unevaluated filter", TRUE, {{1}, {2}})
                DbSelectArea("flt_rows")
                Check.True(Eof())
                Check.False(Bof())
                DbSetFilter("Id = 0")
                DbGoTop()
                Check.True(Bof() .AND. Eof())
                VAR saved := RecNo()
                SELECT Id FROM flt_rows WHERE Id < 3 INTO CURSOR flt_out
                VerifyTable(2, "Filter hides all rows", TRUE, {{1}, {2}})
                DbSelectArea("flt_rows")
                Check.Equal(saved, RecNo())
                Check.True(Bof() .AND. Eof())
                OrdSetFocus("byid")
                SELECT Id FROM flt_rows WHERE Id = 4 INTO CURSOR flt_out
                VerifyTable(1, "An empty filtered view can still have matching index keys", TRUE, {{4}})
                DbSelectArea("flt_rows")
                Check.True(Bof() .AND. Eof())
                UPDATE flt_rows SET Grp = 9 WHERE Id = 4
                Check.Equal(1, (INT)_TALLY)
                DbGoTo(4)
                Check.Equal(9, (INT)FieldGet(2))
                Check.Equal("Id = 0", DbFilter())
            })
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD NestedDmlSources(disabled AS LOGIC) AS VOID
            WithRows(disabled, { =>
                CREATE CURSOR flt_copy (Id I, Grp I)
                DbSetFilter("Id = 2")
                INSERT INTO flt_copy SELECT Id, Grp FROM flt_rows WHERE Id IN (1, 3, 5)
                Check.Equal(3, (INT)_TALLY)
                UPDATE flt_copy SET Grp = (SELECT MAX(s.Id) FROM flt_rows s WHERE s.Grp = flt_copy.Grp)
                Check.Equal(3, (INT)_TALLY)
                SELECT Id, Grp FROM flt_copy ORDER BY Id INTO CURSOR flt_out
                VerifyTable(3, "Updates use unfiltered correlated rows", TRUE, {{1,3}, {3,3}, {5,5}})
                DELETE FROM flt_copy WHERE flt_copy.Id IN (SELECT Id FROM flt_rows WHERE Id < 5)
                Check.Equal(2, (INT)_TALLY)
                SET DELETED ON
                SELECT Id FROM flt_copy INTO CURSOR flt_out
                VerifyTable(1, "Deleted rows stay hidden", TRUE, {{5}})
                DbSelectArea("flt_copy")
                Check.Equal("Id = 2", DbFilter())
                DbGoTop()
                Check.True(Eof())
                DbSelectArea("flt_rows")
                Check.Equal("Id = 2 .OR. Id = 4", DbFilter())
            })
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD CallbackNavigation(disabled AS LOGIC) AS VOID
            WithRows(disabled, { =>
                SELECT * FROM flt_rows INTO CURSOR flt_side READWRITE
                DbSetFilter("Id = 1 .OR. Id = 5")
                DbGoTo(3)
                SELECT Id FROM flt_rows WHERE SqlFilterProbe(Id) > 0 INTO CURSOR flt_out
                VerifyTable(5, "Callback sees the original filters", TRUE, {{1}, {2}, {3}, {4}, {5}})
                UPDATE flt_rows SET Grp = 9 WHERE SqlFilterProbe(Id) > 0
                Check.Equal(5, (INT)_TALLY)
                DELETE FROM flt_rows WHERE SqlFilterProbe(Id) > 0
                Check.Equal(5, (INT)_TALLY)
            })
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD SnapshotRestoreFailure(disabled AS LOGIC) AS VOID
            WithRows(disabled, { =>
                OrdSetFocus("byid")
                OrdScope(0, 2)
                DbGoTop()
                DbSkip(-1)
                Check.True(Bof())
                VAR blocked := TRUE
                LOCAL predicate := {|| OpaqueFilter(blocked) } AS CODEBLOCK
                DbSetFilter(predicate, "Id = 5")
                VAR failure := Check.ThrowsAny<Exception>({ =>
                    SELECT a.Id FROM flt_rows a JOIN flt_rows b ON a.Id = b.Id INTO CURSOR flt_out
                })
                Check.Contains("SQL evaluated a work-area filter", failure:ToString())
                Check.Equal(1, RuntimeState.DataSession:OpenAliases:Count)
                Check.Equal("FLT_ROWS", Alias())
                blocked := FALSE
                DbGoTop()
                Check.Equal(5, (INT)RecNo())
            })
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD CallbackChanges(disabled AS LOGIC) AS VOID
            WithRows(disabled, { =>
                SELECT Id FROM flt_rows WHERE SqlChangeFilter(Id, .T.) > 0 INTO CURSOR flt_out
                VerifyTable(5, "Clear during SELECT", TRUE)
                DbSelectArea("flt_rows")
                Check.True(String.IsNullOrEmpty(DbFilter()))
                UPDATE flt_rows SET Grp = 9 WHERE SqlChangeFilter(Id, .F.) > 0
                Check.Equal(5, (INT)_TALLY)
                Check.Equal("Id = 5", DbFilter())
                DELETE FROM flt_rows WHERE SqlChangeFilter(Id, .T.) > 0
                Check.Equal(5, (INT)_TALLY)
                Check.True(String.IsNullOrEmpty(DbFilter()))
            })
            RETURN
    END CLASS
END NAMESPACE

FUNCTION SqlFilterProbe(id AS INT) AS INT
    VAR previous := Select()
    TRY
        FOREACH VAR source IN <STRING>{"flt_rows", "flt_side"}
            DbSelectArea(source)
            VAR saved := RecNo()
            TRY
                DbGoTop()
                Check.Equal(IIF(source == "flt_rows", 2, 1), (INT)RecNo())
                DbSkip()
                Check.Equal(IIF(source == "flt_rows", 4, 5), (INT)RecNo())
                DbSkip()
                Check.True(Eof())
            FINALLY
                DbGoTo(saved)
            END TRY
        NEXT
    FINALLY
        DbSelectArea(previous)
    END TRY
    RETURN id

FUNCTION SqlChangeFilter(id AS INT, removeFilter AS LOGIC) AS INT
    IF id == 1
        VAR previous := Select()
        TRY
            DbSelectArea("flt_rows")
            IF removeFilter
                DbClearFilter()
            ELSE
                DbSetFilter("Id = 5")
            ENDIF
        FINALLY
            DbSelectArea(previous)
        END TRY
    ENDIF
    RETURN id

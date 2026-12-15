USING XSharp.TestSupport
USING System
USING System.Collections.Generic
USING System.IO
USING XSharp.RDD
USING XSharp.RDD.Enums
USING System.Diagnostics
USING System.Threading
USING Xunit
USING XunitAssert := Xunit.Assert

#include "FoxProSql.xh"

BEGIN NAMESPACE XSharp.EmbeddedSQL.Tests


    PUBLIC CLASS PublicationReadTests
        PRIVATE STATIC METHOD Measure(expected AS INT, probes AS INT, work AS Action) AS List<INT>
            VAR metrics := TYPEOF(DBFVFP):Assembly:GetType("XSharp.RDD.DbReadMetrics", TRUE)
            VAR field := metrics:GetField("Counts", System.Reflection.BindingFlags.NonPublic | System.Reflection.BindingFlags.Static)
            VAR values := INT[]{10}
            field:SetValue(NULL, values)
            TRY
                work()
            FINALLY
                field:SetValue(NULL, NULL)
            END TRY
            VAR counters := List<INT>{values}
            XunitAssert.Equal(expected, counters[1])
            XunitAssert.Equal(expected, counters[2])
            XunitAssert.Equal(probes, counters[3])
            RETURN counters

        PRIVATE STATIC METHOD OpenRows() AS VOID
            CREATE TABLE access_rows FREE (id I, grp I, note M, qty I NULL)
            INSERT INTO access_rows VALUES (1, 3, "one", NULL)
            INSERT INTO access_rows VALUES (2, 3, "two", 4)
            INDEX ON id TAG byid CANDIDATE
            INDEX ON grp TAG bygrp
            DbGoTo(1)
            Measure(0, 0, { => XunitAssert.Equal(1, (INT)FieldGet(1)) })
            DbCloseArea()
            XunitAssert.True(DbUseArea(TRUE, "DBFVFP", Path.Combine(SetDefault(), "access_rows.dbf"), "access_rows", TRUE, FALSE))
            OrdSetFocus("byid")
            DbGoTo(1)
            RETURN

        [Fact];
        PUBLIC METHOD IndependentReadsAndExplicitOrderSeek() AS VOID
            RunInEmbeddedSqlScope({ =>
                OpenRows()
                VAR stats := Measure(1, 0, { => XunitAssert.Equal(1, (INT)FieldGet(1)) })
                XunitAssert.True(stats[5] > 0)
                XunitAssert.Equal(1, stats[7])
                Measure(2, 0, { =>
                    XunitAssert.Equal("one", (STRING)FieldGet(3))
                    XunitAssert.True(IsNull(FieldGet(4)))
                })
                Measure(1, 0, { => XunitAssert.True(Seek(2, "access_rows", "byid")) })
                XunitAssert.True(Found())
                XunitAssert.Equal(2, (INT)RecNo())
                Measure(1, 0, { => XunitAssert.True(Seek(3, "access_rows", "bygrp")) })
                XunitAssert.Equal(1, (INT)RecNo())
                XunitAssert.Equal("BYID", ((STRING)OrdName()):ToUpperInvariant())
                Measure(1, 0, { => XunitAssert.False(Seek(9, "access_rows", 2)) })
                XunitAssert.False(Found())
                XunitAssert.Equal("BYID", ((STRING)OrdName()):ToUpperInvariant())
                USING VAR probe := FileStream{Path.Combine(SetDefault(), "access_rows.dbf"), FileMode.Open, FileAccess.ReadWrite, FileShare.ReadWrite}
                XunitAssert.ThrowsAny<Error>({ => Seek(1, "access_rows", "missing") })
                CheckLockByte(probe, 281474976710656L, FALSE)
                XunitAssert.Equal("BYID", ((STRING)OrdName()):ToUpperInvariant())
                OrdSetFocus(0)
                Measure(1, 0, { => XunitAssert.True(DbSeekFox(3, "bygrp", NIL, TRUE)) })
                XunitAssert.Equal(2, (INT)RecNo())
                XunitAssert.Equal(0, (INT)OrdNumber())
                CheckLockByte(probe, 281474976710656L, FALSE)
            }, FALSE)
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD NestedStatementsAndAliases(baseline AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                OpenRows()
                CREATE TABLE other_rows FREE (id I)
                INSERT INTO other_rows VALUES (2)
                DbCloseArea()
                XunitAssert.True(DbUseArea(TRUE, "DBFVFP", Path.Combine(SetDefault(), "other_rows.dbf"), "other_rows", TRUE, TRUE))
                // READWRITE avoids the separate shared reopen of a read-only result cursor.
                VAR stats := Measure(1, 1, { =>
                    SELECT a.id, b.note FROM access_rows a JOIN access_rows b ON a.id = b.id INTO CURSOR same_rows READWRITE
                })
                XunitAssert.True(stats[4] > 0)
                XunitAssert.Equal(2, (INT)RecCount())
                DbCloseArea()
                Measure(2, 2, { =>
                    SELECT a.id FROM access_rows a WHERE a.id IN (SELECT id FROM other_rows) INTO CURSOR nested_rows READWRITE
                })
                XunitAssert.Equal(2, (INT)FieldGet(1))
                DbCloseArea()
                DbSelectArea("access_rows")
                VAR reader := (IVfpOrderRead)RuntimeState.DataSession:CurrentWorkarea
                Measure(2, 1, { =>
                    BEGIN USING VAR outer := reader:BeginOrderRead()
                        SELECT a.id FROM access_rows a JOIN other_rows b ON a.id = b.id INTO CURSOR inner_rows READWRITE
                        DbCloseArea()
                        DbSelectArea("access_rows")
                        XunitAssert.True(Seek(1, "access_rows", "byid"))
                    END USING
                })
                Measure(1, 0, { => XunitAssert.Equal(1, (INT)FieldGet(1)) })
            }, baseline)
            RETURN
    END CLASS
END NAMESPACE

USING System
USING System.Collections.Generic
USING XSharp.TestSupport
USING Xunit
USING Check := Xunit.Assert

#include "FoxProSql.xh"

BEGIN NAMESPACE XSharp.EmbeddedSQL.Tests
    PUBLIC CLASS AutoIncrementExpressionTests
        // Expected counters and steps captured with VFP 9.0.7423, ENGINEBEHAVIOR 90.
        [Theory, InlineData("1+2", 3, 1), InlineData("2.5", 2, 1), ;
            InlineData("-2.9 STEP 2.9", -2, 2), InlineData("-0.8 STEP 255.99", 0, 255), ;
            InlineData("(1+2)*3 STEP ABS(-5)", 9, 5), InlineData("MAX(1,2) STEP MIN(3,4)", 2, 3), ;
            InlineData("-$2.5 STEP $1.9999", -2, 1), InlineData("1e2 STEP 0x0F", 100, 15), ;
            InlineData("IIF(.F.,missingvar,5) STEP LEN('ABC')", 5, 3), ;
            InlineData("2147483647.9", Int32.MaxValue, 1), InlineData("-2147483647.9", -2147483647, 1), ;
            InlineData("2147483647+2", -2147483647, 1), InlineData("-2147483649", Int32.MaxValue, 1), ;
            InlineData("4294967297 STEP 4294967297", 1, 1), InlineData("2^32 + 7 STEP 5/2", 7, 2), ;
            InlineData("2^3^2 STEP 2**3", 64, 8), InlineData("-2^2 STEP 2^2", 4, 4), ;
            InlineData("1e12", -727379968, 1), InlineData("1e20", 0, 1)];
        PUBLIC METHOD NumericOptions(spec AS STRING, counter AS INT, increment AS INT) AS VOID
            RunInEmbeddedSqlScope({ =>
                __SqlCreateCursor("CREATE CURSOR seqrows (id I AUTOINC NEXTVALUE " + spec + " NOT NULL, label C(8))")
                LOCAL ARRAY metadata[1]
                Check.Equal(2, (INT)AFields(metadata))
                Check.Equal(counter, (INT)metadata[1,17])
                Check.Equal(increment, (INT)metadata[1,18])
            }, FALSE)
            RETURN

        [Fact];
        PUBLIC METHOD CallerScope() AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR seeds (seed I, delta I)
                INSERT INTO seeds VALUES (31,6)
                LOCAL seed := 20 AS INT
                PRIVATE delta := 7
                LOCAL ARRAY increments[2]
                increments[1] := 19
                increments[2] := 3
                CREATE CURSOR keyrows (a I AUTOINC NEXTVALUE seed STEP delta, ;
                    b I AUTOINC NEXTVALUE m.seed STEP m.delta, ;
                    c I AUTOINC NEXTVALUE seeds.seed + 2 STEP seeds->delta, ;
                    d I AUTOINC NEXTVALUE increments[1] STEP m.increments[2], ;
                    e I AUTOINC NEXTVALUE m.increments(1) STEP increments(2), label C(4))
                INSERT INTO keyrows (label) VALUES ("one")
                INSERT INTO keyrows (label) VALUES ("two")
                VerifyTable(2, "Caller values", FALSE, {{31,seed,33,19,19,"one"}, {37,seed+7,39,22,22,"two"}})
            }, FALSE)
            RETURN

        [Fact];
        PUBLIC METHOD EvaluationOrder() AS VOID
            RunInEmbeddedSqlScope({ =>
                VAR calls := List<INT>{}
                DifferentialTests.Calls := calls
                TRY
                    CREATE CURSOR traced (a I AUTOINC NEXTVALUE SqlParityProbe(8) STEP SqlParityProbe(4), ;
                        b I AUTOINC NEXTVALUE SqlParityProbe(9) STEP SqlParityProbe(7), label I)
                    INSERT INTO traced (label) VALUES (1)
                    INSERT INTO traced (label) VALUES (2)
                    Check.Equal("8,4,9,7", String.Join(",", calls))
                    calls:Clear()
                    Check.ThrowsAny<Error>({ =>
                        CREATE CURSOR traced (a I AUTOINC NEXTVALUE SqlParityProbe(1) STEP SqlParityProbe(0), ;
                            b I AUTOINC NEXTVALUE SqlParityProbe(9))
                    })
                    Check.Equal("1,0", String.Join(",", calls))
                    calls:Clear()
                    Check.ThrowsAny<Error>({ =>
                        CREATE CURSOR traced (a I AUTOINC NEXTVALUE SqlParityProbe(1), b I AUTOINC NEXTVALUE SUM(a))
                    })
                    Check.Empty(calls)
                    Check.ThrowsAny<DivideByZeroException>({ =>
                        CREATE CURSOR traced (a I AUTOINC NEXTVALUE 1 STEP 1/0)
                    })
                    Check.Equal(2, (INT)RecCount())
                    Check.Equal(16, (INT)DbFieldInfo(DBS_COUNTER, 1))
                FINALLY
                    DifferentialTests.Calls := NULL
                END TRY
            }, FALSE)
            RETURN

        [Theory, InlineData("0 STEP .9", 11), InlineData("0 STEP 256", 11), ;
            InlineData("1 STEP -2147483648", 11), InlineData("1 STEP 4294967296", 11), ;
            InlineData("1 STEP .NULL.", 11), InlineData(".NULL. STEP missingvar", 11), ;
            InlineData("'123'", 11), InlineData(".T.", 11), InlineData("DATE()", 11), ;
            InlineData("m.missingvar", 12), InlineData("missingvar + 1", 12), ;
            InlineData("2147483647+1", 39), InlineData("-2147483648.5", 39), ;
            InlineData("0^-1", 78), InlineData("(-2)**0.5", 78), ;
            InlineData("2^31", 39), InlineData("1 STEP SUM(id)", 10), InlineData("(SELECT id FROM oldrows)", 10)];
        PUBLIC METHOD RejectBeforeMutation(spec AS STRING, code AS INT) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE TABLE oldrows FREE (id I)
                INSERT INTO oldrows VALUES (42)
                VAR column := "seq I AUTOINC NEXTVALUE " + spec
                VAR failure := Check.ThrowsAny<Error>({ => __SqlCreateTable("CREATE TABLE oldrows FREE (" + column + ")") })
                Check.Equal((DWORD)code, failure:SubCode)
                failure := Check.ThrowsAny<Error>({ => __SqlAlterTable("ALTER TABLE oldrows ADD COLUMN " + column) })
                Check.Equal((DWORD)code, failure:SubCode)
                Check.Equal("OLDROWS", Alias():ToUpperInvariant())
                Check.Equal(1, (INT)FCount())
                Check.Equal(42, (INT)FieldGet(1))
            }, FALSE)
            RETURN

        [Fact];
        PUBLIC METHOD AlterAndReopen() AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE TABLE seqrows FREE (id I AUTOINC NEXTVALUE 5+5 STEP 1+2, qty I, label I)
                INSERT INTO seqrows (qty,label) VALUES (4,1)
                CREATE CURSOR sourcevals (qty I)
                INSERT INTO sourcevals VALUES (21)
                LOCAL increment := 3 AS INT
                Check.ThrowsAny<DivideByZeroException>({ =>
                    ALTER TABLE seqrows ALTER COLUMN qty I AUTOINC NEXTVALUE 1/0
                })
                ALTER TABLE seqrows ADD COLUMN seq I AUTOINC NEXTVALUE qty STEP m.increment
                ALTER TABLE seqrows ALTER COLUMN qty I AUTOINC NEXTVALUE qty*2 STEP m.increment+1
                Check.Equal("SOURCEVALS", Alias():ToUpperInvariant())
                DbCloseArea("seqrows")
                Check.True(DbUseArea(TRUE, "DBFVFP", "seqrows.dbf", "seqrows", FALSE, FALSE))
                INSERT INTO seqrows (label) VALUES (2)
                INSERT INTO seqrows (label) VALUES (3)
                VerifyTable(3, "ALTER counters", FALSE, {{10,4,1,0}, {13,42,2,21}, {16,46,3,21+increment}})
            }, FALSE)
            RETURN
    END CLASS
END NAMESPACE

USING System
USING XSharp.TestSupport
USING Xunit
USING Check := Xunit.Assert

#include "FoxProSql.xh"

BEGIN NAMESPACE XSharp.EmbeddedSQL.Tests
    PUBLIC CLASS FunctionInferenceTests
        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD NestedFields(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR fn_rows (id I, txt C(6), amount N(6,2), price Y, opt C(5) NULL)
                INSERT INTO fn_rows VALUES (1, "Ab", 1.25, $2.50, .NULL.)
                FOREACH VAR predicate IN <STRING>{"id < 0", "id = 1"}
                    SELECT LEFT(UPPER(txt), 254) AS ShortTxt, ;
                        REPLICATE('ab', 127) AS LastChar, REPLICATE('abc', 85) AS FirstMemo, ;
                        ROUND(ABS(amount), 12) AS WideNum, ROUND(price, 2) AS MoneyVal, ;
                        ICASE(id = 1, IIF(id > 0, PADR('x', 3), 'hello'), id = 2, 'word', 'longest') AS WithDef, ;
                        ICASE(id = 1, .NULL., id = 2, 'word') AS NoDef, ;
                        IIF(id = 1, .NULL., .NULL.) AS NullOnly, ;
                        LOWER(NVL(opt, 'missing')) AS Coalesced ;
                        FROM fn_rows WHERE &predicate INTO CURSOR fn_out
                    VAR schema := DbStruct()
                    VerifySchemaColumn(schema, 1, "C", 6, 0, FALSE)
                    VerifySchemaColumn(schema, 2, "C", 254, 0, FALSE)
                    VerifySchemaColumn(schema, 3, "M", 4, 0, FALSE)
                    VerifySchemaColumn(schema, 4, "N", 12, 10, FALSE)
                    VerifySchemaColumn(schema, 5, "Y", 8, 4, FALSE)
                    VerifySchemaColumn(schema, 6, "C", 7, 0, FALSE)
                    VerifySchemaColumn(schema, 7, "C", 4, 0, TRUE)
                    VerifySchemaColumn(schema, 8, "L", 1, 0, TRUE)
                    VerifySchemaColumn(schema, 9, "C", 7, 0, FALSE)
                    Check.Equal(IIF(predicate == "id = 1", 1, 0), (INT)_TALLY)
                    IF !Eof()
                        Check.Equal("AB", AllTrim((STRING)FieldGet(1)))
                        Check.Equal(254, ((STRING)FieldGet(2)):Length)
                        Check.Equal(255, ((STRING)FieldGet(3)):Length)
                        Check.Equal(1.25, Convert.ToDouble(FieldGet(4)))
                        Check.Equal("x", AllTrim((STRING)FieldGet(6)))
                        Check.True(IsNull(FieldGet(7)))
                        Check.True(IsNull(FieldGet(8)))
                        Check.Equal("missing", AllTrim((STRING)FieldGet(9)))
                    ENDIF
                    DbCloseArea()
                NEXT
            }, disabled)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD DynamicArguments(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR fn_rows (id I, amount N(20,2))
                INSERT INTO fn_rows VALUES (1, 1.25)
                INSERT INTO fn_rows VALUES (2, 2.50)
                SELECT ROUND(amount, -1) AS Rounded, ROUND(amount, 12) AS HighScale, ;
                    LEFT('abc', id) AS DynSlice, UPPER(SqlDynamicThrowUdf(id)) AS NoEval ;
                    FROM fn_rows WHERE id < 0 INTO CURSOR fn_out
                VAR schema := DbStruct()
                VerifySchemaColumn(schema, 1, "N", 20, 0, FALSE)
                VerifySchemaColumn(schema, 2, "N", 20, 10, FALSE)
                VerifySchemaColumn(schema, 3, "C", 50, 0, FALSE)
                VerifySchemaColumn(schema, 4, "C", 50, 0, TRUE)
                Check.Equal(0, (INT)_TALLY)
                DbCloseArea()

                SELECT IIF(id = 1, .NULL., SqlDynamicIntUdf(id)) AS DynInt, ;
                    IIF(id = 1, .NULL., UPPER(SqlDynamicStringUdf(id))) AS DynText ;
                    FROM fn_rows ORDER BY id INTO CURSOR fn_out
                VerifySchemaColumn(DbStruct(), 1, "I", 4, 0, TRUE)
                VerifySchemaColumn(DbStruct(), 2, "C", 5, 0, TRUE)
                VerifyTable(2, "Nested dynamic branches", TRUE, {{.NULL., .NULL.}, {200, "VAL_2"}})
                Check.ThrowsAny<Error>({ =>
                    SELECT UPPER(SqlDynamicThrowUdf(id)) AS Failed FROM fn_rows INTO CURSOR fn_out
                })
                Check.False(Used("fn_out"))
            }, disabled)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD MaterializedFields(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE DATABASE fn_db
                CREATE TABLE fn_src (grp I, txt C(6))
                INSERT INTO fn_src VALUES (1, "Aa")
                INSERT INTO fn_src VALUES (1, "Bb")
                INSERT INTO fn_src VALUES (2, "Cc")
                CREATE SQL VIEW fn_view AS SELECT grp, LOWER(SUBSTR(txt, 1, 3)) AS label FROM fn_src
                SELECT d.grp, MAX(LEFT(d.label, 2)) AS MaxLabel ;
                    FROM (SELECT grp, label FROM fn_view) d GROUP BY d.grp ORDER BY d.grp INTO CURSOR fn_out
                VerifySchemaColumn(DbStruct(), 2, "C", 2, 0, TRUE)
                VerifyTable(2, "View and derived fields in groups", TRUE, {{1, "bb"}, {2, "cc"}})

                SELECT UPPER(LEFT(label, 1)) AS ShortVal FROM fn_view WHERE grp = 2 ;
                    UNION ALL SELECT PADR(LOWER(LEFT(txt, 2)), 7) FROM fn_src WHERE grp = 2 INTO CURSOR fn_out
                VerifySchemaColumn(DbStruct(), 1, "C", 7, 0, FALSE)
                VerifyTable(2, "Widen function results across UNION branches", TRUE, {{"C"}, {"cc"}})
            }, disabled)
            RETURN
    END CLASS
END NAMESPACE

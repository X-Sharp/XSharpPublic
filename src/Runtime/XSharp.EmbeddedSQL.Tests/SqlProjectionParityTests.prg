USING System
USING XSharp.TestSupport
USING Xunit
USING Check := Xunit.Assert

#include "FoxProSql.xh"

BEGIN NAMESPACE XSharp.EmbeddedSQL.Tests
    PUBLIC CLASS SqlProjectionParityTests
        PRIVATE STATIC METHOD WithAmounts(disabled AS LOGIC, work AS Action) AS VOID
            RunInEmbeddedSqlScope({ =>
                SET DELETED OFF
                CREATE CURSOR pp_rows (grp I, qty I NULL, amt N(6,0) NULL)
                INSERT INTO pp_rows VALUES (1, 1, 1)
                INSERT INTO pp_rows VALUES (1, 2, 1)
                INSERT INTO pp_rows VALUES (1, .NULL., 2)
                INSERT INTO pp_rows VALUES (2, 1, 1)
                INSERT INTO pp_rows VALUES (2, 1, 1)
                INSERT INTO pp_rows VALUES (2, 1, 1)
                INSERT INTO pp_rows VALUES (3, -1, -1)
                INSERT INTO pp_rows VALUES (3, -2, -1)
                INSERT INTO pp_rows VALUES (3, .NULL., -2)
                INSERT INTO pp_rows VALUES (4, .NULL., .NULL.)
                CREATE CURSOR pp_keys (grp I)
                FOR VAR n := 1 TO 5
                    INSERT INTO pp_keys VALUES (n)
                NEXT
                work()
            }, disabled)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD AverageValues(disabled AS LOGIC) AS VOID
            WithAmounts(disabled, { =>
                SELECT grp, AVG(qty) AS whole, AVG(qty) * 2 AS doubled, AVG(amt) AS mean, ;
                    AVG(amt) + 0.00000 AS precise FROM pp_rows GROUP BY grp ORDER BY grp INTO CURSOR pp_out
                VAR schema := DbStruct()
                VerifySchemaColumn(schema, 2, "I", 4, 0, TRUE)
                VerifySchemaColumn(schema, 4, "N", 16, 2, TRUE)
                Check.Equal((REAL8)1.33333, (REAL8)FieldGet(5), 7)
                DbGoTo(3)
                Check.Equal((REAL8)-1.33333, (REAL8)FieldGet(5), 7)
                VerifyTable(4, "Only the projected AVG takes the output precision", TRUE, ;
                    {{1,1,3,1.33}, {2,1,2,1,1}, {3,-1,-3,-1.33}, {4,NULL,NULL,NULL,NULL}})

                SELECT grp FROM pp_rows GROUP BY grp HAVING AVG(qty) > 1 AND AVG(amt) > 1.33 INTO CURSOR pp_out
                VerifyTable(1, "HAVING reads full precision", TRUE, {{1}})
                SELECT AVG(qty), AVG(amt) FROM pp_rows WHERE grp = 5 INTO CURSOR pp_out
                VerifyTable(1, "Empty input", TRUE, {{NULL,NULL}})
            })
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD AverageKeys(disabled AS LOGIC) AS VOID
            WithAmounts(disabled, { =>
                FOREACH VAR ordering IN <STRING>{"whole", "2"}
                    VAR sql := "SELECT TOP 1 grp, AVG(qty) AS whole FROM pp_rows WHERE grp <= 2 GROUP BY grp ORDER BY " + ordering
                    __SqlSelect(sql + " INTO CURSOR pp_out")
                    VerifyTable(2, sql, TRUE, {{1,1}, {2,1}})
                NEXT
                SELECT DISTINCT AVG(qty) AS whole FROM pp_rows WHERE grp <= 2 GROUP BY grp INTO CURSOR pp_out
                VerifyTable(1, "DISTINCT uses the projected average", TRUE, {{1}})
                SELECT AVG(qty) AS whole FROM pp_rows WHERE grp = 1 ;
                    UNION SELECT AVG(qty) FROM pp_rows WHERE grp = 2 INTO CURSOR pp_out
                VerifyTable(1, "UNION compares projected averages", TRUE, {{1}})
            })
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD ScalarAverages(disabled AS LOGIC) AS VOID
            WithAmounts(disabled, { =>
                VAR scalar := SqlOptimizationCount("InMemoryScalarExecutions")
                SELECT (SELECT AVG(qty) FROM pp_rows WHERE grp = 1) * 2 AS projected, ;
                    (SELECT AVG(qty) * 2 FROM pp_rows WHERE grp = 1) AS doubled, ;
                    (SELECT AVG(amt) FROM pp_rows WHERE grp = 1) + 0.00000 AS rounded, ;
                    (SELECT AVG(amt) + 0.00000 FROM pp_rows WHERE grp = 1) AS precise ;
                    FROM pp_keys WHERE grp = 1 INTO CURSOR pp_out
                Check.Equal((REAL8)1.33333, (REAL8)FieldGet(4), 7)
                VerifyTable(1, "Arithmetic inside and outside scalar projections", TRUE, {{2,3,1.33}})
                VerifySqlOptimization("InMemoryScalarExecutions", scalar)

                SELECT (SELECT AVG(qty) / 7.00000 FROM pp_rows WHERE grp = 1) * 10000000 AS scaled, ;
                    (SELECT 1 / 3.00000 FROM pp_rows WHERE grp = 4) * 10000000 AS third ;
                    FROM pp_keys WHERE grp = 1 INTO CURSOR pp_out
                VerifyTable(1, "Outer arithmetic uses the projected scale of a compound expression", TRUE, {{2142900,3333300}})

                VAR plans := SqlOptimizationCount("CorrelatedScalarPlans")
                SELECT k.grp, (SELECT AVG(r.qty) FROM pp_rows r WHERE r.grp = k.grp) * 2 AS projected, ;
                    (SELECT AVG(r.amt) FROM pp_rows r WHERE r.grp = k.grp) + 0.00000 AS rounded ;
                    FROM pp_keys k ORDER BY k.grp INTO CURSOR pp_out
                VerifyTable(5, "Correlated averages with NULL and missing keys", TRUE, ;
                    {{1,2,1.33}, {2,2,1}, {3,-2,-1.33}, {4,NULL,NULL}, {5,NULL,NULL}})
                VerifySqlOptimization("CorrelatedScalarPlans", plans)

                VAR shared := SqlOptimizationCount("SharedCorrelationScans")
                SELECT DISTINCT (SELECT AVG(r.qty) FROM pp_rows r WHERE r.grp = k.grp) AS whole, ;
                    (SELECT SUM(r.qty) FROM pp_rows r WHERE r.grp = k.grp) AS total ;
                    FROM pp_keys k WHERE k.grp <= 2 INTO CURSOR pp_out
                VerifyTable(1, "Shared AVG and SUM agree before DISTINCT", TRUE, {{1,3}})
                VerifySqlOptimization("SharedCorrelationScans", shared)
            })
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD CastResults(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR pp_cast (id I, amt N(6,2))
                INSERT INTO pp_cast VALUES (1, 1.20)
                INSERT INTO pp_cast VALUES (2, 1.40)
                SELECT DISTINCT CAST(amt AS N(6)) AS k FROM pp_cast INTO CURSOR pp_out
                VerifyTable(1, "Rounded DISTINCT", TRUE, {{1}})
                SELECT CAST(amt AS N(6,0)) AS k, COUNT(*) AS hits FROM pp_cast GROUP BY k INTO CURSOR pp_out
                VerifyTable(1, "Rounded group key", TRUE, {{1,2}})
                SELECT CAST(amt AS N(6,0)) AS k FROM pp_cast WHERE id = 1 ;
                    UNION SELECT CAST(amt AS N(6,1)) FROM pp_cast WHERE id = 1 ORDER BY k INTO CURSOR pp_out
                VerifyTable(2, "Branch conversion precedes UNION widening", TRUE, {{1},{1.2}})
                FOREACH VAR filter IN <STRING>{"s.id = 1", "s.id = p.id"}
                    VAR source := "(SELECT CAST(s.amt AS N(6)) FROM pp_cast s WHERE " + filter + ")"
                    __SqlSelect("SELECT p.id = " + source + " AS scalarHit, p.id IN " + source + ;
                        " AS listHit, p.id = ANY " + source + " AS anyHit, p.id = ALL " + source + ;
                        " AS allHit FROM pp_cast p WHERE p.id = 1 INTO CURSOR pp_out")
                    VerifyTable(1, "Membership retains full precision", TRUE, {{TRUE,FALSE,FALSE,FALSE}})
                NEXT
                SELECT CAST('A' AS C(4)) AS txt, 1 AS k FROM pp_cast WHERE id = 1 ;
                    UNION ALL SELECT CAST('A' AS C(2)), 2 FROM pp_cast WHERE id = 2 ORDER BY txt, k INTO CURSOR pp_out
                VerifyTable(2, "UNION compares text at merged width", TRUE, {{"A",1},{"A",2}})
            }, disabled)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD ScalarText(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR pp_text (id I, code C(4))
                INSERT INTO pp_text VALUES (1, "A")
                CREATE CURSOR pp_one (id I)
                INSERT INTO pp_one VALUES (1)
                FOREACH VAR filter IN <STRING>{"", " WHERE t.id = k.id"}
                    VAR source := "FROM pp_text t" + filter
                    VAR sql := i"SELECT (SELECT ALLTRIM(t.code) {source}) AS txt, " + ;
                        i"LEN((SELECT ALLTRIM(t.code) {source})) AS ntrim, LEN((SELECT t.code {source})) AS nfield, " + ;
                        i"LEN((SELECT UPPER(t.code) {source})) AS nupper, " + ;
                        i"LEN((SELECT CAST(ALLTRIM(t.code) AS C(4)) {source})) AS ncast FROM pp_one k"
                    __SqlSelect(sql + " INTO CURSOR pp_out")
                    VerifySchemaColumn(DbStruct(), 1, "V", 4, 0, TRUE)
                    Check.Equal("A", (STRING)FieldGet(1))
                    VerifyTable(1, sql, TRUE, {{"A",1,4,4,4}})
                NEXT
                VAR ansi := RuntimeState.GetValue<LOGIC>(Set.SqlAnsi)
                TRY
                    RuntimeState.SetValue(Set.SqlAnsi, FALSE)
                    VAR lists := SqlOptimizationCount("InMemoryValueListExecutions")
                    FOREACH VAR op IN <STRING>{"IN", "= ANY", "= ALL"}
                        VAR sql := "SELECT 'ABC' " + op + " (SELECT ALLTRIM(code) FROM pp_text) AS trimmed, " + ;
                            "'ABC' " + op + " (SELECT code FROM pp_text) AS padded FROM pp_one"
                        __SqlSelect(sql + " INTO CURSOR pp_out")
                        VerifyTable(1, sql, TRUE, {{TRUE,FALSE}})
                    NEXT
                    VerifySqlOptimization("InMemoryValueListExecutions", lists)
                FINALLY
                    RuntimeState.SetValue(Set.SqlAnsi, ansi)
                END TRY
            }, disabled)
            RETURN

        PRIVATE STATIC METHOD VerifyPreciseRows() AS VOID
            Check.Equal(2, (INT)RecCount())
            Check.Equal((REAL8)1.234567, (REAL8)FieldGet(1), 6)
            DbSkip()
            Check.Equal((REAL8)1.234568, (REAL8)FieldGet(1), 6)
            DbCloseArea()
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD FloatingPointPrecision(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR fp_src (id I, dbl B(6), flt F(12,6), amt N(12,6))
                INSERT INTO fp_src VALUES (1,1.234567,1.234567,1.234567)
                INSERT INTO fp_src VALUES (2,1.234568,1.234568,1.234568)
                SELECT dbl+0, flt+0, dbl*amt, flt*amt, flt-flt, dbl/2, flt/2, dbl+$1 FROM fp_src WHERE id=1 INTO CURSOR fp_out
                VAR schema := DbStruct()
                VerifySchemaColumn(schema, 1, "N", 20, 6, FALSE)
                VerifySchemaColumn(schema, 2, "N", 13, 6, FALSE)
                VerifySchemaColumn(schema, 3, "N", 20, 12, FALSE)
                VerifySchemaColumn(schema, 4, "N", 20, 12, FALSE)
                VerifySchemaColumn(schema, 5, "N", 13, 6, FALSE)
                VerifySchemaColumn(schema, 6, "N", 20, 6, FALSE)
                VerifySchemaColumn(schema, 7, "N", 12, 6, FALSE)
                VerifySchemaColumn(schema, 8, "Y", 8, 4, FALSE)
                Check.Equal((REAL8)1.524155677489, (REAL8)FieldGet(3), 12)
                Check.Equal((REAL8)1.524155677489, (REAL8)FieldGet(4), 12)
                DbCloseArea()
                CREATE CURSOR fp_dest (id I, val N(12,6))
                INSERT INTO fp_dest VALUES (1,0)
                INSERT INTO fp_dest VALUES (2,0)
                FOREACH VAR col IN <STRING>{"dbl","flt"}
                    VAR expr := col + "+0"
                    __SqlSelect("SELECT DISTINCT " + expr + " FROM fp_src ORDER BY 1 INTO CURSOR fp_out")
                    VerifyPreciseRows()
                    __SqlSelect("SELECT id FROM fp_src WHERE " + expr + "<1.2345675 INTO CURSOR fp_out")
                    VerifyTable(1, "Raw predicate", TRUE, {{1}})
                    __SqlSelect("SELECT v FROM (SELECT " + expr + " AS v FROM fp_src) d ORDER BY 1 INTO CURSOR fp_out")
                    VerifyPreciseRows()
                    __SqlSelect("SELECT SUM(" + expr + ") FROM fp_src INTO CURSOR fp_out")
                    Check.Equal((REAL8)2.469135, (REAL8)FieldGet(1), 6)
                    DbCloseArea()
                    UPDATE fp_dest SET val=0
                    __SqlUpdate("UPDATE fp_dest SET val=(SELECT s." + expr + " FROM fp_src s WHERE s.id=fp_dest.id)")
                    SELECT val FROM fp_dest ORDER BY id INTO CURSOR fp_out
                    VerifyPreciseRows()
                NEXT
                SELECT CAST(NULL AS B(6))+flt FROM fp_src WHERE id=1 INTO CURSOR fp_out
                VerifyTable(1, "Typed NULL", TRUE, {{NULL}})
                SELECT dbl*amt FROM fp_src WHERE .F. INTO CURSOR fp_out
                VerifySchemaColumn(DbStruct(), 1, "N", 20, 12, FALSE)
                VerifyTable(0, "Empty input keeps precision", TRUE)
            }, disabled)
            RETURN
    END CLASS
END NAMESPACE

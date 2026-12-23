USING System
USING System.Collections.Generic
USING XSharp.TestSupport
USING Xunit
USING Check := Xunit.Assert

#include "FoxProSql.xh"

BEGIN NAMESPACE XSharp.EmbeddedSQL.Tests
    PUBLIC CLASS SqlAggregateOperandTests
        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD NumericPrecision(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR ao_prices (id I, price N(12,6) NULL)
                INSERT INTO ao_prices VALUES (1, 0.000012)
                INSERT INTO ao_prices VALUES (2, 0.000012)
                SELECT SUM(NVL(price,0)), AVG(NVL(price,0)), SUM(-price), SUM(ABS(price)), SUM(ROUND(price,6)), ;
                    SUM(DISTINCT EVL(price,0)), AVG(-id), AVG(NVL(id,0)), AVG(-id) * 2 ;
                    FROM ao_prices INTO CURSOR ao_out
                VAR schema := DbStruct()
                FOR VAR col := 1 TO 6
                    VerifySchemaColumn(schema, col, "N", 16, 6, TRUE)
                NEXT
                VerifySchemaColumn(schema, 7, "N", 16, 2, TRUE)
                VerifySchemaColumn(schema, 8, "N", 16, 2, TRUE)
                VerifyTable(1, "Unary and wrapped numeric operands retain their scale", TRUE, ;
                    {{0.000024,0.000012,-0.000024,0.000024,0.000024,0.000012,-1.5,1.5,-3}})

                SELECT AVG(id), AVG(CAST(id AS I)), AVG(ABS(id)), AVG(IIF(id>1,id,id)), SUM(-id) ;
                    FROM ao_prices INTO CURSOR ao_out
                VerifySchemaColumn(DbStruct(), 5, "N", 16, 0, TRUE)
                VerifyTable(1, "Only direct integer averages truncate", TRUE, {{1,1,1.5,1.5,-3}})
                SELECT SUM(val), AVG(val) FROM (SELECT NVL(price,0) AS val FROM ao_prices) d INTO CURSOR ao_out
                VerifyTable(1, "Derived numeric totals", TRUE, {{0.000024,0.000012}})

                INSERT INTO ao_prices VALUES (3, .NULL.)
                SELECT SUM(NVL(price,0)), AVG(ROUND(price,6)), SUM(-price) FROM ao_prices WHERE id=3 INTO CURSOR ao_out
                VerifyTable(1, "Fallback zero and all-NULL operands", TRUE, {{0,NULL,NULL}})
                SELECT SUM(NVL(price,0)), AVG(ABS(price)) FROM ao_prices WHERE id=4 INTO CURSOR ao_out
                VerifySchemaColumn(DbStruct(), 1, "N", 16, 6, TRUE)
                VerifySchemaColumn(DbStruct(), 2, "N", 16, 6, TRUE)
                VerifyTable(1, "No input rows", TRUE, {{NULL,NULL}})

                VAR calls := List<INT>{}
                DifferentialTests.Calls := calls
                TRY
                    SELECT SUM(IIF(SqlParityProbe(id)=1,price,0)), SUM(SqlParityProbe(id+10)) ;
                        FROM ao_prices WHERE id<3 INTO CURSOR ao_out
                    VerifySchemaColumn(DbStruct(), 1, "N", 16, 6, TRUE)
                    VerifySchemaColumn(DbStruct(), 2, "N", 20, 4, TRUE)
                    VerifyTable(1, "Known and dynamic function results", TRUE, {{0.000012,23}})
                    Check.Equal("1,11,2,12", String.Join(",", calls))
                FINALLY
                    DifferentialTests.Calls := NULL
                END TRY
            }, disabled)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD CurrencyPrecision(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR ao_cost (grp I, amt Y NULL)
                VAR large := (CURRENCY)500000000000000m
                VAR debit := (CURRENCY)-500000000000000m
                INSERT INTO ao_cost VALUES (1, m.large)
                INSERT INTO ao_cost VALUES (1, $0.0003)
                INSERT INTO ao_cost VALUES (1, m.debit)
                INSERT INTO ao_cost VALUES (2, $0.0001)
                INSERT INTO ao_cost VALUES (2, $0.0002)
                INSERT INTO ao_cost VALUES (3, .NULL.)
                SELECT grp, SUM(NVL(amt,amt)), AVG(-amt), SUM(ICASE(grp=1,amt,amt)) ;
                    FROM ao_cost GROUP BY grp ORDER BY 1 INTO CURSOR ao_out
                VAR schema := DbStruct()
                FOR VAR col := 2 TO 4
                    VerifySchemaColumn(schema, col, "Y", 8, 4, TRUE)
                NEXT
                VerifyTable(3, "Currency cancellation, negative midpoint and NULL", TRUE, ;
                    {{1,(CURRENCY)0.0003m,(CURRENCY)-0.0001m,(CURRENCY)0.0003m}, ;
                     {2,(CURRENCY)0.0003m,(CURRENCY)-0.0002m,(CURRENCY)0.0003m}, {3,NULL,NULL,NULL}})

                CREATE CURSOR ao_keys (grp I)
                INSERT INTO ao_keys VALUES (1)
                INSERT INTO ao_keys VALUES (4)
                SELECT k.grp, (SELECT SUM(NVL(a.amt,a.amt)) FROM ao_cost a WHERE a.grp=k.grp) AS total, ;
                    (SELECT SUM(-a.amt) FROM ao_cost a WHERE a.grp=k.grp) AS negated, ;
                    (SELECT AVG(NVL(amt,amt)) FROM ao_cost WHERE grp=1) AS mean ;
                    FROM ao_keys k ORDER BY 1 INTO CURSOR ao_out
                VerifyTable(2, "Correlated and independent currency totals", TRUE, ;
                    {{1,(CURRENCY)0.0003m,(CURRENCY)-0.0003m,(CURRENCY)0.0001m}, {4,NULL,NULL,(CURRENCY)0.0001m}})
                INSERT INTO ao_cost VALUES (9, m.large)
                INSERT INTO ao_cost VALUES (9, m.large)
                Check.ThrowsAny<OverflowException>({ =>
                    SELECT SUM(NVL(amt,amt)) FROM ao_cost WHERE grp=9 INTO CURSOR ao_out
                })
                Check.False(Used("ao_out"))
            }, disabled)
            RETURN
    END CLASS
END NAMESPACE

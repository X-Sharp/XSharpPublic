USING System
USING System.Collections.Generic
USING XSharp.TestSupport
USING XSharp.VFP
USING Xunit
USING Check := Xunit.Assert

#include "FoxProSql.xh"

BEGIN NAMESPACE XSharp.EmbeddedSQL.Tests
    PUBLIC CLASS CorrelatedUnionSafetyTests
        PRIVATE CONST Independent := "SELECT s.Id FROM cus_static s WHERE SqlParityProbe(s.Id) = 7" AS STRING
        PRIVATE CONST Correlated := "SELECT d.Id FROM cus_detail d WHERE d.Id = p.Grp AND " AS STRING

        PRIVATE STATIC METHOD Verify(branches AS STRING, calls AS STRING) AS VOID
            VAR scalar := SqlOptimizationCount("CorrelatedScalarPlans")
            VAR memo := SqlOptimizationCount("CorrelatedScalarCachePlans")
            VAR existsPlans := SqlOptimizationCount("CorrelatedExistsPlans")
            VAR inPlans := SqlOptimizationCount("CorrelatedInPlans")
            FOREACH VAR predicate IN <STRING>{"p.Wanted =", "EXISTS", "p.Wanted IN"}
                DifferentialTests.Calls:Clear()
                VAR sql := i"SELECT p.Id FROM cus_parent p WHERE {predicate} ({branches}) ORDER BY p.Id INTO CURSOR cus_result"
                __SqlSelect(sql)
                VerifyTable(2, sql, TRUE, {{1}, {2}})
                Check.Equal(calls, String.Join(",", DifferentialTests.Calls))
            NEXT
            Check.Equal(scalar, SqlOptimizationCount("CorrelatedScalarPlans"))
            Check.Equal(memo, SqlOptimizationCount("CorrelatedScalarCachePlans"))
            Check.Equal(existsPlans, SqlOptimizationCount("CorrelatedExistsPlans"))
            Check.Equal(inPlans, SqlOptimizationCount("CorrelatedInPlans"))
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD ReuseMixedMembership(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR cu_parent (id I)
                INSERT INTO cu_parent VALUES (1)
                INSERT INTO cu_parent VALUES (2)
                CREATE CURSOR cu_child (id I)
                INSERT INTO cu_child VALUES (1)
                CREATE CURSOR cu_fixed (id I NULL)
                INSERT INTO cu_fixed VALUES (2)
                VAR branches := "SELECT c.id FROM cu_child c WHERE c.id=p.id UNION ALL SELECT f.id FROM cu_fixed f"
                FOREACH VAR op IN <STRING>{" IN ", " NOT IN "}
                    VAR sql := "SELECT p.id FROM cu_parent p WHERE p.id" + op + "(" + branches + ") ORDER BY p.id INTO CURSOR cu_out"
                    VAR query := FoxEmbeddedSQL.ParseSqlSelect(sql)
                    FOR VAR pass := 1 TO 3
                        DbSelectArea("cu_fixed")
                        DbGoTop()
                        FieldPut(1, IIF(pass == 2, NULL, IIF(pass == 1, 2, 3)))
                        FoxEmbeddedSQL.ExecuteSelect(query)
                        IF op == " IN "
                            VerifyTable(IIF(pass == 1, 2u, 1u), sql, TRUE, IIF(pass == 1, {{1},{2}}, {{1}}))
                        ELSE
                            VerifyTable(IIF(pass == 3, 1u, 0u), sql, TRUE, IIF(pass == 3, {{2}}, {}))
                        ENDIF
                    NEXT
                NEXT
            }, disabled)
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD VolatileBranches(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                VAR saved := RuntimeState.Optimize
                TRY
                    SET OPTIMIZE ON
                    DifferentialTests.Calls := List<INT>{}
                    CREATE CURSOR cus_parent (Id I, Grp I, Wanted I)
                    INSERT INTO cus_parent VALUES (1, 3, 7)
                    INSERT INTO cus_parent VALUES (2, 3, 7)
                    CREATE CURSOR cus_static (Id I)
                    INSERT INTO cus_static VALUES (7)
                    CREATE CURSOR cus_detail (Id I)
                    INSERT INTO cus_detail VALUES (3)

                    VAR emptyBranch := Correlated + "d.Id < 0"
                    Verify(Independent + " UNION " + emptyBranch, "7,7")
                    Verify(emptyBranch + " UNION ALL " + Independent, "7,7")
                    Verify("SELECT d.Id FROM cus_detail d WHERE (d.Id) == p.Grp AND d.Id < 0 UNION ALL " + Independent, "7,7")
                    Verify(emptyBranch + " UNION ALL " + Independent + " UNION " + emptyBranch, "7,7")
                    Verify("SELECT SqlParityProbe(s.Id) AS Id FROM cus_static s UNION ALL " + emptyBranch, "7,7,7,7")
                    // Rejecting the later branch must not cause an extra call while planning the first.
                    Verify(Independent + " UNION ALL " + Correlated + "SqlParityProbe(d.Id) < 0", "7,3,7,3")

                    // A simple EXISTS validates its projection without evaluating it.
                    DifferentialTests.Calls:Clear()
                    VAR before := SqlOptimizationCount("CorrelatedExistsPlans")
                    SELECT p.Id FROM cus_parent p WHERE EXISTS ;
                        (SELECT SqlParityProbe(d.Id) FROM cus_detail d WHERE d.Id = p.Grp) INTO CURSOR cus_result
                    VerifyTable(2, "Unused EXISTS projection", TRUE, {{1}, {2}})
                    Check.Empty(DifferentialTests.Calls)
                    Check.Equal(IIF(disabled, 0, 1), SqlOptimizationCount("CorrelatedExistsPlans") - before)
                FINALLY
                    DifferentialTests.Calls := NULL
                    RuntimeState.Optimize := saved
                END TRY
            }, disabled)
            RETURN
    END CLASS
END NAMESPACE

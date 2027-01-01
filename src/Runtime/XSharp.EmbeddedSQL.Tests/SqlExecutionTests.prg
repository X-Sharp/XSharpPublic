USING XSharp.TestSupport
USING System
USING System.Collections.Generic
USING XSharp.Parsers
USING Xunit

#include "FoxProSql.xh"

BEGIN NAMESPACE XSharp.EmbeddedSQL.Tests

    PUBLIC CLASS SqlExecutionTests
        [Fact];
        PUBLIC METHOD TranslatedCastExpressions() AS VOID
            #xtranslate AsWholeNumber(<value>) => CAST(<value> AS I NOT NULL)
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR amounts (amount N(8,2) NULL, kind C(1))
                LOCAL targetType := "C" AS STRING
                INSERT INTO amounts VALUES (AsWholeNumber(12.75), VARTYPE(CAST(1 AS (targetType))))
                INSERT INTO amounts VALUES (.NULL., "X")
                SELECT AsWholeNumber(amount) AS whole, VARTYPE(kind) AS fieldtype, kind ;
                    FROM amounts WHERE kind <> 'X' INTO CURSOR translated
                Xunit.Assert.Equal(1, (INT) RecCount())
                Xunit.Assert.Equal(12, (INT) FieldGet(1))
                Xunit.Assert.Equal("C", (STRING) FieldGet(2))
                Xunit.Assert.Equal("C", (STRING) FieldGet(3))
                VAR failure := Xunit.Assert.ThrowsAny<XSharp.Error>({ =>
                    SELECT AsWholeNumber(amount) AS whole FROM amounts INTO CURSOR invalidcast
                })
                Xunit.Assert.Equal(2159u, failure:SubCode)
                Xunit.Assert.False(Used("invalidcast"))
            }, FALSE)
            RETURN

        [Theory];
        [InlineData(42, FALSE)];
        [InlineData(42, TRUE)];
        [InlineData(719, FALSE)];
        [InlineData(719, TRUE)];
        PUBLIC METHOD CandidateTraversal(seed AS INT, ordered AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => CheckCandidateTraversal(seed, ordered) }, FALSE)
            RETURN

        [Theory];
        [InlineData(FALSE)];
        [InlineData(TRUE)];
        PUBLIC METHOD DmlCandidates(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => CheckDmlCandidates(disabled) }, disabled)
            RETURN

        [Theory];
        [InlineData("SELECT id FROM src WHERE id = 1 ORDER")];
        [InlineData("SELECT id FROM src WHERE id = 1 GROUP")];
        [InlineData("SELECT id FROM src ORDER BY")];
        [InlineData("SELECT id FROM src GROUP BY")];
        [InlineData("UPDATE src SET id = 1 WHERE")];
        [InlineData("DELETE FROM src WHERE")];
        PUBLIC METHOD MissingOperand(command AS STRING) AS VOID
            RunInEmbeddedSqlScope({ => CheckMissingOperand(command) }, FALSE)
            RETURN

        [Theory];
        [InlineData(FALSE)];
        [InlineData(TRUE)];
        PUBLIC METHOD PredicateFailures(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => CheckPredicateFailures() }, disabled)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD LiteralMembership(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                VAR optimize := RuntimeState.Optimize
                VAR ansi := RuntimeState.GetValue<LOGIC>(Set.SqlAnsi)
                VAR exact := RuntimeState.GetValue<LOGIC>(Set.Exact)
                TRY
                    SET OPTIMIZE ON
                    CREATE CURSOR lit_rows (Id I, Qty N(8,2) NULL, Code V(8))
                    INSERT INTO lit_rows VALUES (1, .NULL., "AB")
                    INSERT INTO lit_rows VALUES (2, -1.25, "ABC")
                    INSERT INTO lit_rows VALUES (3, 10.50, "O'Brien")
                    __SqlSelect("SELECT .T. AS Flag, 3.125 AS Price, 'O''Brien' AS Label, {^2024-02-29} AS DayVal, " + ;
                        "{^2024-02-29 12:34:56} AS Stamp FROM lit_rows WHERE .T. AND Id IN (1, 3, 3) INTO CURSOR lit_out")
                    VAR stamp := DateTime{2024, 2, 29, 12, 34, 56}
                    VerifyTable(2, "Repeated typed literals", TRUE, ;
                        {{TRUE,3.125,"O'Brien",{^2024-02-29},stamp}, {TRUE,3.125,"O'Brien",{^2024-02-29},stamp}})

                    SELECT Qty IN (10.50, 10.50, NULL) AS Hit, Qty NOT IN (.NULL., 10.5) AS Miss, ;
                        INLIST(Qty, (-1.25), 0) AS Listed, ISNULL(Qty) IN (.F.) AS HasQty FROM lit_rows INTO CURSOR lit_out
                    VerifyTable(3, "NULL candidates, matching duplicates and unknown misses", TRUE, ;
                        {{NULL,NULL,NULL,FALSE}, {NULL,NULL,TRUE,TRUE}, {TRUE,FALSE,FALSE,TRUE}})

                    SELECT a.Id, COUNT(b.Id) FROM lit_rows a LEFT JOIN lit_rows b ON a.Id = b.Id AND b.Id IN (1, 3) ;
                        WHERE a.Id BETWEEN 1 AND 3 AND a.Code LIKE 'A%' GROUP BY a.Id HAVING COUNT(b.Id) IN (0, 1) ;
                        ORDER BY a.Id INTO CURSOR lit_out
                    VerifyTable(2, "Literal predicates across joined and grouped rows", TRUE, {{1,1}, {2,0}})

                    VAR sql := "SELECT Code IN ('AB', 'O''Brien') AS SqlHit, INLIST(Code, 'AB', 'O''Brien') AS HostHit " + ;
                        "FROM lit_rows INTO CURSOR lit_out"
                    RuntimeState.SetValue(Set.Exact, TRUE)
                    RuntimeState.SetValue(Set.SqlAnsi, FALSE)
                    __SqlSelect(sql)
                    VerifyTable(3, "SQL prefix match and exact host comparison", TRUE, {{TRUE,TRUE}, {TRUE,FALSE}, {TRUE,TRUE}})
                    RuntimeState.SetValue(Set.SqlAnsi, TRUE)
                    __SqlSelect(sql)
                    VerifyTable(3, "Reused SQL text observes SET ANSI", TRUE, {{TRUE,TRUE}, {FALSE,FALSE}, {TRUE,TRUE}})
                FINALLY
                    RuntimeState.SetValue(Set.Exact, exact)
                    RuntimeState.SetValue(Set.SqlAnsi, ansi)
                    RuntimeState.Optimize := optimize
                END TRY
            }, disabled)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD MembershipArgumentOrder(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR eval_rows (Id I, Qty I NULL)
                INSERT INTO eval_rows VALUES (1, .NULL.)
                INSERT INTO eval_rows VALUES (2, 2)
                INSERT INTO eval_rows VALUES (3, 33)
                PRIVATE wanted := 2
                DifferentialTests.Calls := List<INT>{}
                TRY
                    SELECT SqlParityProbe(Id) IN (1, SqlParityProbe(Id + 10), m.wanted, SqlParityProbe(Id + 20)) AS Hit, ;
                        INLIST(Qty, 2, SqlParityProbe(Id + 30)) AS Listed FROM eval_rows INTO CURSOR eval_out
                    VerifyTable(3, "Mixed lists evaluate each row", TRUE, {{TRUE,NULL}, {TRUE,TRUE}, {FALSE,TRUE}})
                    Xunit.Assert.Equal("31,31," + "1,31,2,12,32,3,13,23,33", String.Join(",", DifferentialTests.Calls))
                FINALLY
                    DifferentialTests.Calls := NULL
                END TRY
                VAR sql := "SELECT Id FROM eval_rows WHERE Id IN (1, m.wanted) INTO CURSOR eval_out"
                __SqlSelect(sql)
                VerifyTable(2, "Dynamic operand", TRUE, {{1}, {2}})
                m.wanted := 3
                __SqlSelect(sql)
                VerifyTable(2, "Dynamic operand after reassignment", TRUE, {{1}, {3}})

                // A match skips both later comparisons and later SQL list operands.
                SELECT Id FROM eval_rows WHERE Id = 1 AND Id IN (1, 'one') INTO CURSOR eval_out
                VerifyTable(1, "First match skips later comparisons", TRUE, {{1}})
                VAR mismatch := Xunit.Assert.ThrowsAny<Error>({ =>
                    SELECT Id FROM eval_rows WHERE Id = 1 AND Id IN ('one', 1) INTO CURSOR eval_out
                })
                Xunit.Assert.Equal(107u, mismatch:SubCode)
                Xunit.Assert.False(Used("eval_out"))
                SELECT Id FROM eval_rows WHERE Id IN (1, 2, 3, CAST(Id AS D)) INTO CURSOR eval_out
                VerifyTable(3, "Skip invalid conversion after match", TRUE, {{1},{2},{3}})
                SELECT Id FROM eval_rows WHERE Id NOT IN (1, .NULL., 2, 3, SqlDynamicThrowUdf(Id)) INTO CURSOR eval_out
                VerifyTable(0, "NOT IN stops on a match after NULL", TRUE)
                SELECT Id IN (1, .NULL., 2) AS hit, Id NOT IN (.NULL., 1, 2) AS miss FROM eval_rows INTO CURSOR eval_out
                VerifyTable(3, "A NULL item does not decide the result", TRUE, {{TRUE,FALSE},{TRUE,FALSE},{NULL,NULL}})
                VAR rejected := Xunit.Assert.ThrowsAny<Error>({ =>
                    SELECT Id FROM eval_rows WHERE Id IN (CAST(Id AS D), Id) INTO CURSOR eval_out
                })
                Xunit.Assert.Equal(1532u, rejected:SubCode)
                FOREACH VAR predicate IN <STRING>{"Id IN (2, SqlDynamicThrowUdf(Id))", "Qty IN (2, SqlDynamicThrowUdf(Id))", ;
                    "INLIST(Id, 1, SqlDynamicThrowUdf(Id))", "INLIST(Qty, 2, SqlDynamicThrowUdf(Id))"}
                    VAR failure := Xunit.Assert.ThrowsAny<Error>({ =>
                        __SqlSelect("SELECT Id FROM eval_rows WHERE " + predicate + " INTO CURSOR eval_out")
                    })
                    Xunit.Assert.Contains("Dynamic UDF error for id 1", failure:Message)
                    Xunit.Assert.False(Used("eval_out"))
                NEXT
                SELECT Id FROM eval_rows WHERE Id > 0 OR Id IN (1, SqlDynamicThrowUdf(Id)) INTO CURSOR eval_out
                VerifyTable(3, "Short-circuited membership skips its arguments", TRUE, {{1}, {2}, {3}})
                UPDATE eval_rows SET Qty=9 WHERE Id IN (1,2,3,CAST(Id AS D))
                Xunit.Assert.Equal(3, (INT)_TALLY)
                DELETE FROM eval_rows WHERE Id NOT IN (1,2,3,CAST(Id AS D))
                Xunit.Assert.Equal(0, (INT)_TALLY)
            }, disabled)
            RETURN

        [Theory];
        [InlineData(FALSE)];
        [InlineData(TRUE)];
        PUBLIC METHOD AlterPreservesCursorRules(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => CheckAlterCursorRules() }, disabled)
            RETURN

        [Theory];
        [InlineData(FALSE)];
        [InlineData(TRUE)];
        PUBLIC METHOD ScalarAssignments(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => CheckScalarAssignments() }, disabled)
            RETURN

        [Fact];
        PUBLIC METHOD FailedSchemaMutation() AS VOID
            RunInEmbeddedSqlScope({ => CheckFailedSchemaMutation() }, FALSE)
            RETURN
    END CLASS

END NAMESPACE

STATIC FUNCTION CheckMissingOperand(command AS STRING) AS VOID
    VAR parser := SQLParser.FromCommand(command)
    LOCAL accepted AS LOGIC
    TRY
        DO CASE
        CASE command:StartsWith("UPDATE")
            accepted := parser:ParseUpdateStatement(OUT VAR _)
        CASE command:StartsWith("DELETE")
            accepted := parser:ParseDeleteStatement(OUT VAR _)
        OTHERWISE
            accepted := parser:ParseSelectStatement(OUT VAR _)
        ENDCASE
    CATCH AS ArgumentException
        RETURN
    END TRY
    IF accepted
        THROW Exception{"Unexpectedly accepted " + command}
    ENDIF
    RETURN

STATIC FUNCTION CheckCandidateTraversal(seed AS INT, ordered AS LOGIC) AS VOID
    CREATE CURSOR scanrows (Id I, Grp I, Units I)
    VAR generator := Random{seed}
    FOR VAR n := 1 TO 120
        DbAppend()
        FieldPut(1, n)
        FieldPut(2, generator:Next(5))
        FieldPut(3, generator:Next(4))
    NEXT
    IF !DbCreateOrder("GroupTag",, "Grp")
        THROW Exception{"Could not index scanrows"}
    ENDIF
    IF !ordered
        OrdSetFocus(0)
    ENDIF
    IF seed == 719
        DbSetFilter("Id > 10")
    ENDIF
    FOREACH VAR condition IN <STRING>{"Grp = 2 AND Units = 1", "Grp = 2 OR Units = 1", ;
            "NOT (Grp = 2)", "Grp = 9", "Grp >= 0", "Grp IN (2, 4) AND Units > 1"}
        VAR baseline := ScanCandidateIds(condition, TRUE)
        VAR optimized := ScanCandidateIds(condition, FALSE)
        IF baseline != optimized
            THROW Exception{"Different record order or source position for " + condition}
        ENDIF
    NEXT
    RETURN

STATIC FUNCTION ScanCandidateIds(condition AS STRING, disabled AS LOGIC) AS STRING
    AppContext.SetSwitch(XSharp.VFP.EmbeddedSqlRuntimeOptions.DisableOptimizationsSwitch, disabled)
    DbSelectArea("scanrows")
    DbGoTop()
    __SqlSelect("SELECT Id FROM scanrows WHERE " + condition + " INTO CURSOR scanresult")
    VAR ids := List<INT>{}
    DbGoTop()
    DO WHILE !Eof()
        ids:Add((INT)FieldGet(1))
        DbSkip()
    ENDDO
    DbCloseArea()
    DbSelectArea("scanrows")
    RETURN String.Join(",", ids) + "/" + RecNo():ToString()

STATIC FUNCTION CheckDmlCandidates(disabled AS LOGIC) AS VOID
    CREATE CURSOR dmlrows (Id I, Grp I, Units I)
    INSERT INTO dmlrows VALUES (1, 2, 0)
    INSERT INTO dmlrows VALUES (2, 2, 1)
    INSERT INTO dmlrows VALUES (3, 3, 1)
    IF !DbCreateOrder("GroupTag",, "Grp")
        THROW Exception{"Could not index dmlrows"}
    ENDIF
    OrdSetFocus(0)
    DbGoTop()
    VAR lastCandidate := IIF(disabled .OR. !RuntimeState.Optimize, 3, 2)
    UPDATE dmlrows SET Units = 9 WHERE Grp = 2 AND Units = 1
    IF _TALLY != 1 .OR. RecNo() != lastCandidate
        THROW Exception{"UPDATE must apply the residual and retain the last candidate"}
    ENDIF
    DELETE FROM dmlrows WHERE Grp = 9
    IF _TALLY != 0 .OR. RecNo() != lastCandidate
        THROW Exception{"Empty DELETE must preserve position"}
    ENDIF
    DELETE FROM dmlrows WHERE Grp = 2 AND Units = 0
    IF _TALLY != 1 .OR. RecNo() != lastCandidate
        THROW Exception{"DELETE must apply the residual and retain the last candidate"}
    ENDIF
    SetDeleted(TRUE)
    SELECT Id, Units FROM dmlrows ORDER BY Id INTO CURSOR dmlresult
    VerifyTable(2, "DML survivors", TRUE, {{2, 9}, {3, 1}})
    RETURN

STATIC FUNCTION CheckPredicateFailures() AS VOID
    CREATE CURSOR bad_pred (Id I, Qty I NULL)
    INSERT INTO bad_pred VALUES (1, .NULL.)
    CREATE CURSOR probe_rows (ProbeId I)
    INSERT INTO probe_rows VALUES (1)
    DbSelectArea("bad_pred")
    DbSetFilter("Id = 1")
    VAR originalArea := Select()
    // VFP 9 propagates predicate evaluation errors consistently across WHERE,
    // grouped/row HAVING, INNER/LEFT JOIN ON, UPDATE WHERE, and DELETE WHERE.
    FOREACH VAR command IN <STRING>{ ;
            "SELECT Id FROM bad_pred WHERE CAST(Qty AS I NOT NULL) = 1 INTO CURSOR failed_pred", ;
            "SELECT COUNT(*) AS Total FROM bad_pred GROUP BY Qty HAVING CAST(Qty AS I NOT NULL) = 1 INTO CURSOR failed_pred", ;
            "SELECT Id FROM bad_pred HAVING CAST(Qty AS I NOT NULL) = 1 INTO CURSOR failed_pred", ;
            "SELECT b.Id FROM bad_pred b JOIN probe_rows p ON CAST(b.Qty AS I NOT NULL) = p.ProbeId INTO CURSOR failed_pred", ;
            "SELECT b.Id FROM bad_pred b LEFT JOIN probe_rows p ON CAST(b.Qty AS I NOT NULL) = p.ProbeId INTO CURSOR failed_pred", ;
            "UPDATE bad_pred SET Id = 2 WHERE CAST(Qty AS I NOT NULL) = 1", ;
            "DELETE FROM bad_pred WHERE CAST(Qty AS I NOT NULL) = 1"}
        LOCAL caught := FALSE AS LOGIC
        TRY
            DO CASE
            CASE command:StartsWith("UPDATE")
                __SqlUpdate(command)
            CASE command:StartsWith("DELETE")
                __SqlDelete(command)
            OTHERWISE
                __SqlSelect(command)
            ENDCASE
        CATCH failure AS Exception
            IF !failure:ToString():Contains("CAST expression does not accept NULL")
                THROW
            ENDIF
            caught := TRUE
        END TRY
        IF !caught .OR. Used("failed_pred") .OR. Select() != originalArea .OR. DbFilter() != "Id = 1"
            THROW Exception{"Unexpected failure or leaked state for " + command}
        ENDIF
        DbGoTop()
        IF Deleted() .OR. FieldGet(1) != 1
            THROW Exception{"Failed predicate mutated a record"}
        ENDIF
    NEXT
    // Short-circuited conjunctions must still avoid evaluating unreachable failing terms.
    SELECT Id FROM bad_pred WHERE Id = 999 AND CAST(Qty AS I NOT NULL) = 1 INTO CURSOR short_circuit_pred
    VerifyTable(0, "Short-circuited AND should not evaluate failing RHS", TRUE)
    RETURN

STATIC FUNCTION CheckScalarAssignments() AS VOID
    CREATE CURSOR scalar_rows (Id I, Qty I NULL, DayVal D NULL, Missing L, Listed L NULL, ;
        InRange L NULL, Rounded I NULL, Stamp T NULL, DayCopy D NULL)
    INSERT INTO scalar_rows (Id, Qty, DayVal) VALUES (1, NULL, NULL)
    INSERT INTO scalar_rows (Id, Qty, DayVal) VALUES (2, 25, {^2024-02-29})

    SqlExpressionEvaluationCount := 0
    UPDATE scalar_rows SET Missing = ISNULL(Qty), ;
        Listed = INLIST(CountSqlExpression(Qty), CountSqlExpression(1), CountSqlExpression(25)), ;
        InRange = BETWEEN(Qty, 1, 25), Rounded = ROUND(CountSqlExpression(Qty), CountSqlExpression(-1)), ;
        Stamp = DTOT(DayVal), DayCopy = TTOD(DTOT(DayVal))
    Xunit.Assert.Equal(2, (INT)_TALLY)
    Xunit.Assert.Equal(10, SqlExpressionEvaluationCount)
    SELECT Missing, Listed, InRange, Rounded, Stamp, DayCopy FROM scalar_rows ORDER BY Id INTO CURSOR scalar_result
    VerifyTable(2, "Scalar assignments preserve SQL NULL and evaluate each argument once", TRUE, ;
        {{.T., NULL, NULL, NULL, NULL, NULL}, {.F., .T., .T., 30, System.DateTime{2024, 2, 29}, {^2024-02-29}}})

    SELECT DTOT(.NULL.) AS Stamp, TTOD(.NULL.) AS DayCopy, ROUND(.NULL., 0) AS Rounded ;
        FROM scalar_rows WHERE Id < 0 INTO CURSOR scalar_empty
    VerifyTable(0, "Empty scalar results retain their column types", FALSE)
    VerifyFieldType("scalar_empty", "Stamp", "T:0", "DTOT returns DateTime")
    VerifyFieldType("scalar_empty", "DayCopy", "D:0", "TTOD returns Date")
    VerifyFieldType("scalar_empty", "Rounded", "N:0", "ROUND returns Numeric")
    RETURN

STATIC FUNCTION CheckFailedSchemaMutation() AS VOID
    CREATE TABLE restore_rows FREE (Id I, Notes M)
    INSERT INTO restore_rows VALUES (1, "original")
    LOCAL rejected := FALSE AS LOGIC
    TRY
        ALTER TABLE restore_rows ADD COLUMN Id I
    CATCH AS Exception
        rejected := TRUE
    END TRY
    IF !rejected .OR. !Used("restore_rows")
        THROW Exception{"A duplicate column must leave the original table open"}
    ENDIF
    DbSelectArea("restore_rows")
    DbGoTop()
    IF FCount() != 2 .OR. RecCount() != 1 .OR. FieldGet(2) != "original"
        THROW Exception{"Failed ALTER damaged the table or its memo"}
    ENDIF
    ALTER TABLE restore_rows ADD COLUMN Extra I
    SELECT Id, Notes, Extra FROM restore_rows INTO CURSOR restored
    VerifyTable(1, "A subsequent ALTER should still work", TRUE, {{1, "original", 0}})
    RETURN

STATIC FUNCTION CheckAlterCursorRules() AS VOID
    CREATE CURSOR rule_rows (Qty I CHECK Qty < 10 ERROR "upper bound", ;
        CHECK Qty >= 0 ERROR "lower bound")
    INSERT INTO rule_rows VALUES (3)
    ALTER TABLE rule_rows ADD COLUMN Extra I
    TRY
        UPDATE rule_rows SET Qty = -1
        Xunit.Assert.True(FALSE, "Expected the original record rule after ADD COLUMN")
    CATCH failure AS Error
        Xunit.Assert.Equal(1583u, failure:SubCode)
    END TRY
    ALTER TABLE rule_rows DROP COLUMN Extra
    TRY
        INSERT INTO rule_rows VALUES (-1)
        Xunit.Assert.True(FALSE, "Expected the original record rule after DROP COLUMN")
    CATCH failure AS Error
        Xunit.Assert.Equal(1583u, failure:SubCode)
    END TRY
    TRY
        UPDATE rule_rows SET Qty = 12
        Xunit.Assert.True(FALSE, "Expected the original field rule after DROP COLUMN")
    CATCH failure AS Error
        Xunit.Assert.Equal(1582u, failure:SubCode)
    END TRY
    INSERT INTO rule_rows VALUES (4)
    SELECT Qty FROM rule_rows ORDER BY Qty INTO CURSOR ruleResult
    VerifyTable(2, "Valid rows survive both ALTER operations", TRUE, {{3}, {4}})
    RETURN

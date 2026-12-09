// VfpCompatTests.prg
//
// xUnit tests for the VfpCompat*Tests scenarios: SQL commands and syntax that
// existing VFP code uses against DBF tables, collected from existing VFP code.
// Every scenario runs with the query optimizer enabled and disabled.
// Skipped tests reproduce a known gap listed in TODO.txt; the Skip text describes it.
// Once the gap is fixed, remove the Skip and the test becomes a regression test.
//
USING System
USING Xunit

BEGIN NAMESPACE FoxEmbeddedSql.Tests

    PUBLIC CLASS VfpCompatSelectTests
        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD SelectStar(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatSelectStar() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD SelectFields(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatSelectFields() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD SelectWhereLogical(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatSelectWhereLogical() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD SelectWhereString(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatSelectWhereString() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD SelectWhereNumeric(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatSelectWhereNumeric() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD SelectWhereNegativeNumber(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatSelectWhereNegativeNumber() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD SelectWhereAnd(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatSelectWhereAnd() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD SelectWhereOr(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatSelectWhereOr() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD SelectOrderByAsc(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatSelectOrderByAsc() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD SelectOrderByDesc(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatSelectOrderByDesc() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD SelectTopN(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatSelectTopN() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD SelectDistinct(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatSelectDistinct() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD SelectIntoCursor(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatSelectIntoCursor() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD OrderByAscDesc(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatOrderByAscDesc() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD TopPercent(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatTopPercent() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD TopPercentOrdered(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatTopPercentOrdered() }, disableOptimizations)
            RETURN

    END CLASS

    PUBLIC CLASS VfpCompatWhereTests
        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD WhereIsNull(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatWhereIsNull() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD WhereIsNotNull(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatWhereIsNotNull() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD WhereIn(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatWhereIn() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD WhereNotIn(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatWhereNotIn() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD WhereBetween(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatWhereBetween() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD WhereNotBetween(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatWhereNotBetween() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD WhereDateGreaterOrEqual(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatWhereDateGreaterOrEqual() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD WhereDateBetween(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatWhereDateBetween() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD WhereGroupedOrThenAnd(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatWhereGroupedOrThenAnd() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD WhereAndThenGroupedOr(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatWhereAndThenGroupedOr() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD WhereNestedGroups(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatWhereNestedGroups() }, disableOptimizations)
            RETURN

    END CLASS

    PUBLIC CLASS VfpCompatAggregateTests
        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD AggCountStar(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatAggCountStar() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD AggSum(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatAggSum() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD AggAvg(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatAggAvg() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD AggMinMax(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatAggMinMax() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD AggGroupByCount(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatAggGroupByCount() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD AggGroupBySum(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatAggGroupBySum() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD HavingCountStar(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatHavingCountStar() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD HavingSumAmount(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatHavingSumAmount() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD GroupByTwoColumns(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatGroupByTwoColumns() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD GroupByTwoColumnsHaving(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatGroupByTwoColumnsHaving() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD GroupByExpressionAlias(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatGroupByExpressionAlias() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD GroupByExpressionPosition(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatGroupByExpressionPosition() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD HavingFunctionCall(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatHavingFunctionCall() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD HavingNegativeNumber(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatHavingNegativeNumber() }, disableOptimizations)
            RETURN

    END CLASS

    PUBLIC CLASS VfpCompatColumnExpressionTests
        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD ColumnFunctionCall(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatColumnFunctionCall() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD ColumnExpressionAlias(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatColumnExpressionAlias() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD ColumnPlainAndExpression(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatColumnPlainAndExpression() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD ColumnNestedFunctionCalls(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatColumnNestedFunctionCalls() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD ColumnExpressionWithWhere(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatColumnExpressionWithWhere() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD ColumnExpressionWithOrderBy(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatColumnExpressionWithOrderBy() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD ColumnArithmeticParenthesized(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatColumnArithmeticParenthesized() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD ColumnArithmeticBare(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatColumnArithmeticBare() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD ColumnArithmeticSubtract(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatColumnArithmeticSubtract() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD ColumnArithmeticDivide(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatColumnArithmeticDivide() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD OrderByExpressionAlias(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatOrderByExpressionAlias() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD OrderByExpressionPositionDesc(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatOrderByExpressionPositionDesc() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD OrderByExpressionAliasDesc(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatOrderByExpressionAliasDesc() }, disableOptimizations)
            RETURN

        [Theory(Skip := "Known gap, see TODO.txt [SELECT]: var.property in a SQL expression is resolved as alias.field (Argument error, Invalid fieldname MULTIPLIER); VFP 9 reads it as a property"), InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD ColumnObjectPropertyOfLocal(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatColumnObjectPropertyOfLocal() }, disableOptimizations)
            RETURN

    END CLASS

    PUBLIC CLASS VfpCompatJoinTests
        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD InnerJoin(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatInnerJoin() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD InnerJoinWhere(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatInnerJoinWhere() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD InnerJoinFields(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatInnerJoinFields() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD LeftOuterJoin(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatLeftOuterJoin() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD RightOuterJoin(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatRightOuterJoin() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD JoinOrderByTwoColumns(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatJoinOrderByTwoColumns() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD SelfJoin(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatSelfJoin() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD ChainedJoinThreeTables(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatChainedJoinThreeTables() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD InnerJoinArithmeticColumn(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatInnerJoinArithmeticColumn() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD LeftOuterJoinArithmeticMatched(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatLeftOuterJoinArithmeticMatched() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD LeftOuterJoinArithmeticUnmatched(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatLeftOuterJoinArithmeticUnmatched() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD RightOuterJoinArithmeticColumn(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatRightOuterJoinArithmeticColumn() }, disableOptimizations)
            RETURN

        [Theory(Skip := "Known gap, see TODO.txt [SELECT]: var.property in a SQL expression is resolved as alias.field (Argument error, Invalid fieldname MULTIPLIER); VFP 9 reads it as a property"), InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD JoinObjectPropertyInExpression(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatJoinObjectPropertyInExpression() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD JoinIntoCursorNumericColumns(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatJoinIntoCursorNumericColumns() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD JoinIntoCursorArithmeticColumn(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatJoinIntoCursorArithmeticColumn() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD RightOuterThenLeftOuter(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatRightOuterThenLeftOuter() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD RightOuterThenInner(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatRightOuterThenInner() }, disableOptimizations)
            RETURN

    END CLASS

    PUBLIC CLASS VfpCompatDmlTests
        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD InsertColumnList(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatInsertColumnList() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD InsertNumericAndLogical(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatInsertNumericAndLogical() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD InsertDateLiteral(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatInsertDateLiteral() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD UpdateWhere(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatUpdateWhere() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD UpdateDateLiteral(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatUpdateDateLiteral() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD UpdateAllRows(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatUpdateAllRows() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD DeleteWhere(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatDeleteWhere() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD DeleteAllRows(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatDeleteAllRows() }, disableOptimizations)
            RETURN

    END CLASS

    PUBLIC CLASS VfpCompatAdvancedTests
        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD IntoTable(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatIntoTable() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD IntoTableReopen(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatIntoTableReopen() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD IntoCursorReadWrite(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatIntoCursorReadWrite() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD IntoTableDatabaseName(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatIntoTableDatabaseName() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD DerivedTable(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatDerivedTable() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD DerivedTableOrderBy(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatDerivedTableOrderBy() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD DerivedTableOuterWhere(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatDerivedTableOuterWhere() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD DerivedTableTop(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatDerivedTableTop() }, disableOptimizations)
            RETURN

        [Theory(Skip := "Known gap, see TODO.txt [DDL/DML]: CREATE DATABASE does not open the database, and OPEN DATABASE does not make it current (FoxProCmd.xh); in VFP 9 both make it current"), InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD CreateAndOpenDatabaseMakeItCurrent(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatCreateAndOpenDatabaseMakeItCurrent() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD CreateCursorLongFieldName(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatCreateCursorLongFieldName() }, disableOptimizations)
            RETURN

    END CLASS

    PUBLIC CLASS VfpCompatVariableTests
        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD InsertLocalVariables(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatInsertLocalVariables() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD SelectWhereLocalVariable(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatSelectWhereLocalVariable() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD UpdateLocalVariables(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatUpdateLocalVariables() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD DeleteLocalVariable(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatDeleteLocalVariable() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD UpdateMemoryVariables(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatUpdateMemoryVariables() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD DeleteMemoryVariable(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatDeleteMemoryVariable() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD MissingTableRaisesError(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatMissingTableRaisesError() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD InsertMissingTableRaisesError(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatInsertMissingTableRaisesError() }, disableOptimizations)
            RETURN

    END CLASS

    PUBLIC CLASS VfpCompatSyntaxTests
        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD InsertWithoutColumnList(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatInsertWithoutColumnList() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD InsertWithoutColumnListTooFewValues(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatInsertWithoutColumnListTooFewValues() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD InsertArrayElementValue(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatInsertArrayElementValue() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD InsertNameExpressionWithColumns(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatInsertNameExpressionWithColumns() }, disableOptimizations)
            RETURN

        [Theory(Skip := "Known gap, see TODO.txt [DDL/DML]: INSERT INTO database!table (fields) VALUES (...) does not compile; the INSERT rules of FoxProSql.xh match the table with <(table)>, which does not accept name!name (build with VFPCOMPAT_COMPILE_GAPS to see XS1029)"), InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD InsertDatabaseQualifiedTable(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatInsertDatabaseQualifiedTable() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD WhereLikeFunctionCall(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatWhereLikeFunctionCall() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD WhereLikePrefix(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatWhereLikePrefix() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD UpdateWhereLike(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatUpdateWhereLike() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD DeleteWhereLike(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatDeleteWhereLike() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD HavingLike(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatHavingLike() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD JoinWhereLike(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatJoinWhereLike() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD JoinWhereFunctionCall(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatJoinWhereFunctionCall() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD JoinWhereOtherCursorField(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatJoinWhereOtherCursorField() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD JoinWhereQualifiedOtherCursorField(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatJoinWhereQualifiedOtherCursorField() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD MacroColumnList(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatMacroColumnList() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD MacroUndefinedVariable(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatMacroUndefinedVariable() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD FromNameExpression(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatFromNameExpression() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD IntoCursorNameExpression(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatIntoCursorNameExpression() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD NameExpressionsWithNoFilter(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatNameExpressionsWithNoFilter() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD IntoCursorNoFilter(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatIntoCursorNoFilter() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD IntoArraySingleColumn(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatIntoArraySingleColumn() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD IntoArrayTwoColumns(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatIntoArrayTwoColumns() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD IntoArrayNoRowLeavesArray(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatIntoArrayNoRowLeavesArray() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD IntoArrayOrderByTop(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatIntoArrayOrderByTop() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD IntoArrayWhereLike(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatIntoArrayWhereLike() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD IntoArrayWhereLocalVariable(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatIntoArrayWhereLocalVariable() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD DatabaseLongFieldNamesInCursor(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfpCompatDatabaseLongFieldNamesInCursor() }, disableOptimizations)
            RETURN

    END CLASS

END NAMESPACE

USING XSharp.TestSupport
USING System
USING Xunit

[assembly: CollectionBehavior(DisableTestParallelization := TRUE)];

BEGIN NAMESPACE XSharp.EmbeddedSQL.Tests

    PUBLIC CLASS ParserTests
        [Fact];
        PUBLIC METHOD SqlParser() AS VOID
            RunInEmbeddedSqlScope({ => TestSqlParser() }, FALSE)
            RETURN

        [Fact];
        PUBLIC METHOD AliasArrowFieldParsing() AS VOID
            RunInEmbeddedSqlScope({ => TestAliasArrowFieldParsing() }, FALSE)
            RETURN

        [Fact];
        PUBLIC METHOD FieldResolution() AS VOID
            RunInEmbeddedSqlScope({ => TestFieldResolution() }, FALSE)
            RETURN

        [Fact];
        PUBLIC METHOD TableResolution() AS VOID
            RunInEmbeddedSqlScope({ => TestTableResolution() }, FALSE)
            RETURN

        [Fact];
        PUBLIC METHOD SelectParsing() AS VOID
            RunInEmbeddedSqlScope({ => TestSelectParsing() }, FALSE)
            RETURN

        [Fact];
        PUBLIC METHOD InsertParsing() AS VOID
            RunInEmbeddedSqlScope({ => TestInsertParsing() }, FALSE)
            RETURN

        [Fact];
        PUBLIC METHOD ParserPromotedSqlWords() AS VOID
            RunInEmbeddedSqlScope({ => TestParserPromotedSqlWords() }, FALSE)
            RETURN

        [Fact];
        PUBLIC METHOD SqlKeywordColumns() AS VOID
            RunInEmbeddedSqlScope({ => TestSqlKeywordColumns() }, FALSE)
            RETURN

        [Fact];
        PUBLIC METHOD Vfp9SqlSyntaxParsing() AS VOID
            RunInEmbeddedSqlScope({ => TestVfp9SqlSyntaxParsing() }, FALSE)
            RETURN

        [Fact];
        PUBLIC METHOD CreateViewAndAstChildTraversal() AS VOID
            RunInEmbeddedSqlScope({ => TestCreateViewAndAstChildTraversal() }, FALSE)
            RETURN

        [Fact];
        PUBLIC METHOD SelectOptionsParsing() AS VOID
            RunInEmbeddedSqlScope({ => TestSelectOptionsParsing() }, FALSE)
            RETURN

        [Fact];
        PUBLIC METHOD TokenTypePromotion() AS VOID
            RunInEmbeddedSqlScope({ => TestTokenTypePromotion() }, FALSE)
            RETURN
    END CLASS

    PUBLIC CLASS DdlDmlTests
        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD IndexedCurrencyAndDateTimeKeys(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestIndexedCurrencyAndDateTimeKeys() }, disableOptimizations)
            RETURN

        [Fact];
        PUBLIC METHOD SqlErrorClearsCallerLocals() AS VOID
            LOCAL expected := 42 AS INT
            LOCAL caught := FALSE AS LOGIC
            CREATE CURSOR SqlLocalCleanup (Id I)
            TRY
                INSERT INTO SqlLocalCleanup VALUES (expected)
                TRY
                    SELECT MissingField FROM SqlLocalCleanup WHERE Id = m.expected
                CATCH
                    caught := TRUE
                    Xunit.Assert.False(__HasLocals())
                END TRY
                Xunit.Assert.True(caught)
                SELECT Id FROM SqlLocalCleanup WHERE Id = m.expected INTO CURSOR SqlLocalResult
                VerifyTable(1, "Caller local is available after a caught SQL error", TRUE, {{42}})
            FINALLY
                USE IN SqlLocalCleanup
                IF Used("SqlLocalResult")
                    USE IN SqlLocalResult
                ENDIF
            END TRY
            RETURN

        [Fact];
        PUBLIC METHOD Create() AS VOID
            RunInEmbeddedSqlScope({ => TestCreate() }, FALSE)
            RETURN

        [Theory, InlineData("DBF"), InlineData("DBFNTX"), InlineData("DBFCDX")];
        PUBLIC METHOD ClosedFreeTable(driver AS STRING) AS VOID
            RunInEmbeddedSqlScope({ =>
                RddSetDefault(driver)
                Xunit.Assert.True(DbCreate("freeitems.dbf", {{"id","N",8,0}}, driver, TRUE, "freeitems"))
                DbAppend()
                FieldPut(1, 7)
                DbCloseArea()
                SELECT id FROM freeitems INTO CURSOR freeout
                Xunit.Assert.False(Used("freeitems"))
                Xunit.Assert.Equal("DBFVFP", XSharp.RuntimeState.Workareas:CurrentWorkarea:Driver)
                VerifyTable(1, "Closed legacy table", TRUE, {{7}})
                UPDATE freeitems SET id=8 WHERE id=7
                Xunit.Assert.True(Used("freeitems"))
                DbSelectArea("freeitems")
                Xunit.Assert.Equal(driver, XSharp.RuntimeState.Workareas:CurrentWorkarea:Driver)
                DbGoTop()
                Xunit.Assert.Equal(8, (INT)FieldGet(1))
            }, FALSE)
            RETURN

        [Fact];
        PUBLIC METHOD FoxTableOutputsIgnoreDefaultDriver() AS VOID
            RunInEmbeddedSqlScope({ =>
                RddSetDefault("DBFNTX")
                CREATE TABLE foxsource FREE (id I, qty N(8) NULL)
                Xunit.Assert.Equal("DBFVFP", XSharp.RuntimeState.Workareas:CurrentWorkarea:Driver)
                INSERT INTO foxsource VALUES (7, .NULL.)
                SELECT * FROM foxsource INTO TABLE foxcopy
                Xunit.Assert.Equal("DBFVFP", XSharp.RuntimeState.Workareas:CurrentWorkarea:Driver)
                Xunit.Assert.Equal(7, (INT)FieldGet(1))
                Xunit.Assert.True(IsNull(FieldGet(2)))
                Xunit.Assert.Equal("DBFNTX", RddSetDefault())
            }, FALSE)
            RETURN

        [Fact];
        PUBLIC METHOD CreateFromArrayAndCodePage() AS VOID
            RunInEmbeddedSqlScope({ => TestCreateFromArrayAndCodePage() }, FALSE)
            RETURN

        [Fact];
        PUBLIC METHOD FieldDescriptorRoundTrip() AS VOID
            RunInEmbeddedSqlScope({ => TestFieldDescriptorRoundTrip() }, FALSE)
            RETURN

        [Fact];
        PUBLIC METHOD InvalidFieldDescriptors() AS VOID
            RunInEmbeddedSqlScope({ => TestInvalidFieldDescriptors() }, FALSE)
            RETURN

        [Theory, InlineData("DBF"), InlineData("DBFNTX"), InlineData("DBFCDX")];
        PUBLIC METHOD LegacyFieldDescriptors(driver AS STRING) AS VOID
            RunInEmbeddedSqlScope({ => TestLegacyFieldDescriptors(driver) }, FALSE)
            RETURN

        [Fact];
        PUBLIC METHOD AlterInlineConstraints() AS VOID
            RunInEmbeddedSqlScope({ => TestAlterInlineConstraints() }, FALSE)
            RETURN

        [Fact];
        PUBLIC METHOD AlterConstraintRegistration() AS VOID
            RunInEmbeddedSqlScope({ => TestAlterConstraintRegistration() }, FALSE)
            RETURN

        [Fact];
        PUBLIC METHOD AlterSchemaChanges() AS VOID
            RunInEmbeddedSqlScope({ => TestAlterSchemaChanges() }, FALSE)
            RETURN

        [Fact];
        PUBLIC METHOD MemoPointerLayout() AS VOID
            RunInEmbeddedSqlScope({ => TestMemoPointerLayout() }, FALSE)
            RETURN

        [Fact];
        PUBLIC METHOD AutoIncrementExhaustion() AS VOID
            RunInEmbeddedSqlScope({ => TestAutoIncrementExhaustion() }, FALSE)
            RETURN

        [Fact];
        PUBLIC METHOD CreateKeys() AS VOID
            RunInEmbeddedSqlScope({ => TestCreateKeys() }, FALSE)
            RunInEmbeddedSqlScope({ => TestCreateKeys() }, TRUE)
            RETURN

        [Theory];
        [InlineData(FALSE)];
        [InlineData(TRUE)];
        PUBLIC METHOD CreateRelationships(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestCreateRelationships() }, disableOptimizations)

        [Theory];
        [InlineData(FALSE)];
        [InlineData(TRUE)];
        PUBLIC METHOD ParentRestrictions(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestParentRestrictions() }, disableOptimizations)
            RETURN

        [Theory];
        [InlineData(FALSE)];
        [InlineData(TRUE)];
        PUBLIC METHOD RestrictInsert(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestRestrictInsert() }, disableOptimizations)
            RETURN

        [Fact];
        PUBLIC METHOD CreateChecks() AS VOID
            RunInEmbeddedSqlScope({ => TestCreateChecks() }, FALSE)
            RunInEmbeddedSqlScope({ => TestCreateChecks() }, TRUE)
            RETURN

        [Fact];
        PUBLIC METHOD CreateDefaults() AS VOID
            RunInEmbeddedSqlScope({ => TestCreateDefaults() }, FALSE)
            RunInEmbeddedSqlScope({ => TestCreateDefaults() }, TRUE)
            RETURN

        [Fact];
        PUBLIC METHOD CreateAutoIncrement() AS VOID
            RunInEmbeddedSqlScope({ => TestCreateAutoIncrement() }, FALSE)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD CorrelatedExists(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestCorrelatedExists() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD ExpandedCorrelatedSubqueries(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestExpandedCorrelatedSubqueries() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD DeleteSubqueryPredicates(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestDeleteSubqueryPredicates() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD AliasArrowFieldReferences(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestAliasArrowFieldReferences() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD UpdateFromPhysicalRecords(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestUpdateFromPhysicalRecords() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD JoinedDmlSources(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestJoinedDmlSources() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD ExplicitTargetDelete(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestExplicitTargetDelete() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD SingleTableDelete(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestSingleTableDelete(disableOptimizations) }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD SingleTableUpdate(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestSingleTableUpdate(disableOptimizations) }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD UpdateFrom(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestUpdateFrom() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD DeleteJoin(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestDeleteJoin() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD DeleteMultiSourceAndSubqueryParity(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestDeleteMultiSourceAndSubqueryParity() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD DeleteInSubquery(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestDeleteInSubquery() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD DropTable(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestDropTable() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD AlterTableColumns(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestAlterTableColumns() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD ViewLifecycle(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestViewLifecycle() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD InsertFromSelect(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestInsertFromSelect() }, disableOptimizations)
            RETURN

        [Fact];
        PUBLIC METHOD CreateTables() AS VOID
            RunInEmbeddedSqlScope({ => TestCreateTables() }, FALSE)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD DmlAndCatalogParity(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestDmlAndCatalogParity() }, disableOptimizations)
            RETURN
    END CLASS

    PUBLIC CLASS SelectTests
        [Fact];
        PUBLIC METHOD ValueComparison() AS VOID
            RunInEmbeddedSqlScope({ => TestValueComparison() }, FALSE)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD SelectFunctionality(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestSelectFunctionality() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD DistinctGroupKeys(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestDistinctGroupKeys() }, disableOptimizations)
            RunInEmbeddedSqlScope({ => TestTrailingTabKeys() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD MachineGroupOrder(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestMachineGroupOrder() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD MixedWildcardProjection(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestMixedWildcardProjection() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD FlexibleSelectInto(disableOptimizations AS LOGIC) AS VOID
            TestFlexibleSelectIntoSyntax()
            RunInEmbeddedSqlScope({ => TestFlexibleSelectInto() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD SelectIntoArray(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestSelectIntoArray() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD SelectIntoTable(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestSelectIntoTable() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD DynamicSqlNames(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestDynamicSqlNames() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD ImplicitSelectCursor(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestImplicitSelectCursor() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD ImplicitSelectReplacement(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestImplicitSelectReplacement() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD SelectCursorOptions(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestSelectCursorOptions() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD SelectCursorReuse(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestSelectCursorReuse() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD SelectSourceWorkAreaOwnership(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestSelectSourceWorkAreaOwnership() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD NestedSubqueryFunctionality(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestNestedSubqueryFunctionality() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD CrossJoinFunctionality(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestCrossJoinFunctionality() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD UnionFunctionality(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestUnionFunctionality() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD DeletedCandidateRows(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestDeletedCandidateRows() }, disableOptimizations)
            RETURN

        [Fact];
        PUBLIC METHOD TemporarySqlNames() AS VOID
            RunInEmbeddedSqlScope({ => TestTemporarySqlNames() }, FALSE)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD SelectSourceAcquisitionCleanup(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestSelectSourceAcquisitionCleanup() }, disableOptimizations)
            RETURN

        [Fact];
        PUBLIC METHOD IntermediateCursorCleanup() AS VOID
            RunInEmbeddedSqlScope({ => TestIntermediateCursorCleanup() }, FALSE)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD HashJoin(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestHashJoin() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD TemporalProjections(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestTemporalProjections() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD SelectFunctionProjections(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestSelectFunctionProjections() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD SelectNullability(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestSelectNullability() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD NullableCdxKeyEncoding(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestNullableCdxKeyEncoding() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD LeftOuterJoin(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestLeftOuterJoin() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD CommaAndGroupedOuterJoins(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestCommaAndGroupedOuterJoins() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD RefactoringRegressions(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestRefactoringRegressions() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD LongCursorFieldNames(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestLongCursorFieldNames() }, disableOptimizations)
            RETURN

        [Fact];
        PUBLIC METHOD SqlUdcCommandPrecedence() AS VOID
            RunInEmbeddedSqlScope({ => TestSqlUdcCommandPrecedence() }, FALSE)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD Vfp9SelectCoreAndClauses(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVfp9SelectCoreAndClauses() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD ConvertAndSafetyGuards(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestConvertAndSafetyGuards() }, disableOptimizations)
            RETURN

        [Fact];
        PUBLIC METHOD SelectUDC() AS VOID
            RunInEmbeddedSqlScope({ => TestSelectUDC() }, FALSE)
            RETURN
        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD NestedDerivedSources(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestNestedDerivedSources() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD SelectProjectionNaming(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestSelectProjectionNaming() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD SelectProjectionTypeInference(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestSelectProjectionTypeInference() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD ExtendedCorrelatedSubqueries(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestExtendedCorrelatedSubqueries() }, disableOptimizations)
            RETURN
    END CLASS

    PUBLIC CLASS OptimizerTests
        PRIVATE STATIC METHOD RunWithOrdinalIndexes(work AS Action, disabled AS LOGIC) AS VOID
            VAR saved := RuntimeState.CollationMode
            TRY
                RuntimeState.CollationMode := CollationMode.Ordinal
                RunInEmbeddedSqlScope(work, disabled)
            FINALLY
                RuntimeState.CollationMode := saved
            END TRY
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD TypedEqualityBitmaps(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestTypedEqualityBitmaps() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD IndexedOrPredicate(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestIndexedOrPredicate() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD IndexJoin(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestIndexJoin() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD TypedIndexJoin(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestTypedIndexJoin() }, disableOptimizations)
            RETURN

        [Fact];
        PUBLIC METHOD QueryOptimizer() AS VOID
            RunInEmbeddedSqlScope({ => TestQueryOptimizer() }, FALSE)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD CountStarPlans(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestCountStarPlans() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD IndexMinMax(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestIndexMinMax() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD IndexedEqualityOptimizer(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestIndexedEqualityOptimizer() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD NegatedBitmapPredicate(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestNegatedBitmapPredicate() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD RushmoreAndPerfUpgrades(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestRushmoreAndPerfUpgrades() }, disableOptimizations)
            RETURN

        [Fact];
        PUBLIC METHOD OptimizerBitmap() AS VOID
            RunInEmbeddedSqlScope({ => TestOptimizerBitmap() }, FALSE)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD MembershipBitmap(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestMembershipBitmap() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD MultiTableOptimizer(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestMultiTableOptimizer() }, disableOptimizations)
            RunInEmbeddedSqlScope({ => TestIndexedCrossTableOr() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD BetweenAndBoundedRangeOptimization(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestBetweenAndBoundedRangeOptimization() }, disableOptimizations)
            RunInEmbeddedSqlScope({ => TestDateIndexWithDateTimeBounds() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD ExactBitmapPlans(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestExactBitmapPlans() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD InListAndExactEqualityOptimization(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestInListAndExactEqualityOptimization() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD LikePrefixOptimization(disableOptimizations AS LOGIC) AS VOID
            RunWithOrdinalIndexes({ => TestLikePrefixOptimization() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD IndexSafetyAndCoverageGuards(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestIndexSafetyAndCoverageGuards() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD SmallerLeftHashJoin(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestSmallerLeftHashJoin() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD TinyJoinCrossover(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestTinyJoinCrossover() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD JoinWhereBitmapIntegration(disableOptimizations AS LOGIC) AS VOID
            RunWithOrdinalIndexes({ => TestJoinWhereBitmapIntegration() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD CommaAndMultiwayJoinOptimization(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestCommaAndMultiwayJoinOptimization() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD MultiTagAndCostBasedIndexJoin(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestMultiTagAndCostBasedIndexJoin() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD IndexJoinKeySelection(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestIndexJoinKeySelection() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE, FALSE), InlineData(TRUE, FALSE), InlineData(FALSE, TRUE)];
        PUBLIC METHOD AdaptiveJoin(disableOptimizations AS LOGIC, large AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestAdaptiveJoin(large) }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD AdaptiveJoinSteps(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestAdaptiveJoinSteps() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD JoinHashSwitch(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestJoinHashSwitch() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD PureFunctionVolatilityClassification(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestPureFunctionVolatilityClassification() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD VariableAndMemVarInvariantOptimization(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestVariableAndMemVarInvariantOptimization() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD ExpressionAndFilteredIndexOptimization(disableOptimizations AS LOGIC) AS VOID
            RunWithOrdinalIndexes({ => TestExpressionAndFilteredIndexOptimization() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD CompositeKeyPrefixOptimization(disableOptimizations AS LOGIC) AS VOID
            RunWithOrdinalIndexes({ => TestCompositeKeyPrefixOptimization() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD IndexedIsNullOptimization(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestIndexedIsNullOptimization() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD SubqueryIndexBitmapComposition(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestSubqueryIndexBitmapComposition(disableOptimizations) }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD OuterAndGroupedJoinOptimization(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestOuterAndGroupedJoinOptimization(disableOptimizations) }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD SelfJoinsAndSelfCorrelatedSubqueries(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestSelfJoinsAndSelfCorrelatedSubqueries(disableOptimizations) }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD CurrencyAggregates(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestCurrencyAggregates(disableOptimizations) }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD SinglePassCorrelatedScalarAndInMemoryExists(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestSinglePassCorrelatedScalarAndInMemoryExists(disableOptimizations) }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD InMemoryScalarAndValueListSubqueries(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestInMemoryScalarAndValueListSubqueries(disableOptimizations) }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD CorrelatedUnionSubqueryOptimization(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestCorrelatedUnionSubqueryOptimization(disableOptimizations) }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD SelectOptionsParity(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestSelectOptionsParity() }, disableOptimizations)
            RETURN
    END CLASS

    PUBLIC CLASS DatabaseIsolationTests
        [Fact];
        PUBLIC METHOD DbcCatalogAndSessionIsolation() AS VOID
            RunInEmbeddedSqlScope({ => TestDbcCatalogAndSessionIsolation() }, FALSE)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD DatabaseAdapterAndSchemaIsolation(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestDatabaseAdapterAndSchemaIsolation() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD OptimizerCapabilitiesAndLexer(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestOptimizerCapabilitiesAndLexer() }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD TokenTypeRuntimeAndIndexBehavior(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestTokenTypeRuntimeAndIndexBehavior() }, disableOptimizations)
            RETURN
    END CLASS
END NAMESPACE

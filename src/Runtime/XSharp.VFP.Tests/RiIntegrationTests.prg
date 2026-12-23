USING Xunit
BEGIN NAMESPACE XSharp.VFP.Tests
    [Xunit.Trait("Suite", "EmbeddedSQL")];
    PUBLIC CLASS RiIntegrationTests
        [Theory];
        [InlineData(FALSE)];
        [InlineData(TRUE)];
        PUBLIC METHOD RiCandidateFailure(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestRiCandidateFailure() }, disableOptimizations)
            RETURN

        [Theory];
        [InlineData(FALSE)];
        [InlineData(TRUE)];
        PUBLIC METHOD RiTemporal(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestRiTemporal() }, disableOptimizations)
            RETURN

        [Theory];
        [InlineData(FALSE)];
        [InlineData(TRUE)];
        PUBLIC METHOD RiInvalid(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestRiInvalid() }, disableOptimizations)
            RETURN

        [Theory];
        [InlineData(FALSE)];
        [InlineData(TRUE)];
        PUBLIC METHOD RiMultiple(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestRiMultiple() }, disableOptimizations)
            RETURN

        [Theory];
        [InlineData(FALSE)];
        [InlineData(TRUE)];
        PUBLIC METHOD RiConversions(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestRiConversions() }, disableOptimizations)
            RETURN

        [Theory];
        [InlineData(FALSE)];
        [InlineData(TRUE)];
        PUBLIC METHOD RiChain(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestRiChain() }, disableOptimizations)
            RETURN

        [Theory];
        [InlineData(FALSE)];
        [InlineData(TRUE)];
        PUBLIC METHOD RiParentExpression(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestRiParentExpression() }, disableOptimizations)
            RETURN

        [Theory];
        [InlineData(FALSE)];
        [InlineData(TRUE)];
        PUBLIC METHOD RiCascade(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestRiCascade() }, disableOptimizations)
            RETURN

        [Theory];
        [InlineData(FALSE)];
        [InlineData(TRUE)];
        PUBLIC METHOD RiExpression(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestRiExpression() }, disableOptimizations)
            RETURN

        [Theory];
        [InlineData(FALSE)];
        [InlineData(TRUE)];
        PUBLIC METHOD RiSelf(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => TestRiSelf() }, disableOptimizations)
            RETURN

        [Fact];
        PUBLIC METHOD VfpRuntimeIsolationFixes() AS VOID
            RunInEmbeddedSqlScope({ => TestVfpRuntimeIsolationFixes() }, FALSE)
            RETURN

    END CLASS
END NAMESPACE

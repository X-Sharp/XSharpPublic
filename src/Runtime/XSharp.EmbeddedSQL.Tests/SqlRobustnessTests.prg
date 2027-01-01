USING XSharp.TestSupport
USING System
USING Xunit

BEGIN NAMESPACE XSharp.EmbeddedSQL.Tests
    [Xunit.Trait("Verification", "Durability")];
    PUBLIC CLASS SqlRobustnessTests
        [Theory, InlineData("sql-parser"), InlineData("sql-resources"), InlineData("sql-constraints")];
        PUBLIC METHOD IsolatedChecks(role AS STRING) AS VOID
            RunInEmbeddedSqlScope({ =>
                USING VAR worker := TransactionWorker{role, Guid.NewGuid():ToString("N")}
                VAR extended := Environment.GetEnvironmentVariable("XSHARP_SQL_STRESS") == "1"
                Xunit.Assert.Equal(0, worker:Finish(IIF(extended, 900000, 60000)))
            }, FALSE)
            RETURN
    END CLASS
END NAMESPACE

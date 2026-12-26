USING XSharp.TestSupport
USING Xunit
USING Check := Xunit.Assert

#include "FoxProSql.xh"

BEGIN NAMESPACE XSharp.EmbeddedSQL.Tests
    PUBLIC CLASS SqlBranchTraversalTests
        PRIVATE STATIC METHOD VerifyAliasError(sql AS STRING, qualifier AS STRING) AS VOID
            VAR failure := Check.ThrowsAny<Error>({ => __SqlSelect(sql + " INTO CURSOR travout") })
            Check.Contains("Unknown table alias in subquery: " + qualifier, failure:Message)
            Check.False(Used("travout"))
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD ValidationOrder(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR travleft (id I)
                CREATE CURSOR travright (id I)
                VAR sources := " FROM travleft l JOIN travright r ON l.id = r.id " + ;
                    "AND EXISTS (SELECT badon.id FROM travright s)"
                VAR filter := " WHERE EXISTS (SELECT badwhere.id FROM travright s)"
                VAR ordering := " ORDER BY (SELECT badorder.id FROM travright s)"
                VerifyAliasError("SELECT (SELECT baditem.id FROM travright s) AS n" + sources + filter + ordering, "baditem")
                VerifyAliasError("SELECT l.id" + sources + filter + ordering, "badwhere")
                VerifyAliasError("SELECT l.id" + sources + ordering, "badorder")
                VerifyAliasError("SELECT l.id" + sources, "badon")

                // Qualifiers inside a single subquery are checked in analysis order, ON before ORDER BY.
                VerifyAliasError("SELECT (SELECT TOP 1 l.id FROM travleft l JOIN travright r ON badon.id = r.id " + ;
                    "ORDER BY badorder.id) AS n FROM travleft t", "badon")
                VerifyAliasError("SELECT l.id FROM travleft l WHERE EXISTS (SELECT r.id FROM travright r " + ;
                    "UNION ALL SELECT badunion.id FROM travright s)", "badunion")
            }, disabled)
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD AliasVisibility(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR travleft (id I, localqty I)
                INSERT INTO travleft VALUES (1, 0)
                CREATE CURSOR travright (qty I)
                INSERT INTO travright VALUES (1)
                VAR prefix := "SELECT l.id FROM travleft l JOIN (SELECT r.qty AS localqty FROM travright r "
                VAR suffix := "GROUP BY localqty HAVING localqty > 0 ORDER BY localqty) d " + ;
                    "ON d.localqty = l.id INTO CURSOR travout"
                VAR failure := Check.ThrowsAny<Error>({ => __SqlSelect(prefix + "WHERE localqty > 0 " + suffix) })
                Check.Contains("Derived table subqueries cannot be correlated", failure:Message)
                Check.False(Used("travout"))
                __SqlSelect(prefix + suffix)
                VerifyTable(1, "Local aliases in GROUP BY, HAVING and ORDER BY", TRUE, {{1}})
            }, disabled)
            RETURN
    END CLASS
END NAMESPACE

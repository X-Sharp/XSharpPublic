USING System
USING XSharp.Parsers
USING XSharp.TestSupport
USING XSharp.VFP
USING Xunit
USING Check := Xunit.Assert

#include "FoxProSql.xh"

BEGIN NAMESPACE XSharp.EmbeddedSQL.Tests
    PUBLIC CLASS SqlViewTraversalTests
        PRIVATE STATIC METHOD WithViews(disabled AS LOGIC, work AS Action) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE DATABASE orderdb
                CREATE TABLE ordchild (parentid I)
                INSERT INTO ordchild VALUES (1)
                INSERT INTO ordchild VALUES (2)
                INSERT INTO ordchild VALUES (2)
                CREATE VIEW ordview AS SELECT parentid FROM ordchild
                CREATE CURSOR ordparent (id I)
                INSERT INTO ordparent VALUES (1)
                INSERT INTO ordparent VALUES (2)
                INSERT INTO ordparent VALUES (3)
                work:Invoke()
            }, disabled)
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD RepeatedOrderSubquery(disabled AS LOGIC) AS VOID
            WithViews(disabled, { =>
                VAR count := RuntimeState.Workareas:OpenAliases:Count
                VAR hits := "(SELECT COUNT(*) FROM ordview c WHERE c.parentid = p.id)"
                VAR sql := "SELECT p.id, " + hits + " AS hits FROM ordparent p ORDER BY " + hits + " DESC INTO CURSOR ordout"
                VAR query := FoxEmbeddedSQL.ParseSqlSelect(sql)
                VAR projected := Check.IsType<SqlSubqueryExpressionContext>(query:SelectList[1]):Subquery
                VAR ordered := Check.IsType<SqlSubqueryExpressionContext>(query:OrderByClause[0]:Expression):Subquery
                Check.True(projected:DerivedTables:ContainsKey("c"))
                Check.True(ordered:DerivedTables:ContainsKey("c"))
                Check.NotSame(projected:DerivedTables["c"], ordered:DerivedTables["c"])
                FOR VAR pass := 1 TO 2
                    FoxEmbeddedSQL.ExecuteSelect(query)
                    VerifyTable(3, sql, TRUE, {{2,2}, {1,1}, {3,0}})
                    Check.Equal(count, RuntimeState.Workareas:OpenAliases:Count)
                NEXT
            })
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD NestedOrderSources(disabled AS LOGIC) AS VOID
            WithViews(disabled, { =>
                VAR sql := "SELECT p.id FROM ordparent p ORDER BY 1 + (SELECT COUNT(*) FROM " + ;
                    "(SELECT parentid FROM ordview WHERE parentid = 1 UNION ALL " + ;
                    "SELECT parentid FROM ordview WHERE parentid = 2) d WHERE d.parentid = p.id) DESC INTO CURSOR ordout"
                __SqlSelect(sql)
                VerifyTable(3, sql, TRUE, {{2}, {1}, {3}})
            })
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD CircularOrderSource(disabled AS LOGIC) AS VOID
            WithViews(disabled, { =>
                CREATE VIEW ordcycle AS SELECT parentid FROM ordchild ORDER BY (SELECT COUNT(*) FROM ORDCYCLE)
                CREATE CURSOR ordout (sentinel I)
                INSERT INTO ordout VALUES (77)
                VAR caller := RuntimeState.Workareas:CurrentWorkarea
                VAR count := RuntimeState.Workareas:OpenAliases:Count
                VAR sql := "SELECT p.id FROM ordparent p ORDER BY " + ;
                    "(SELECT COUNT(*) FROM ordcycle c WHERE c.parentid = p.id) DESC INTO CURSOR ordout"
                VAR failure := Check.ThrowsAny<Error>({ => __SqlSelect(sql) })
                Check.Contains("Circular view reference detected", failure:Message)
                Check.Same(caller, RuntimeState.Workareas:CurrentWorkarea)
                Check.Equal(77, (INT)FieldGet(1))
                Check.Equal(count, RuntimeState.Workareas:OpenAliases:Count)

                DROP VIEW ordcycle
                CREATE VIEW ordcycle AS SELECT parentid FROM ordview
                __SqlSelect(sql)
                VerifyTable(3, sql, TRUE, {{2}, {1}, {3}})
            })
            RETURN
    END CLASS
END NAMESPACE

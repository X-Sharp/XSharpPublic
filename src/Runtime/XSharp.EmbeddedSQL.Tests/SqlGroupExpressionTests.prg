USING System
USING XSharp.TestSupport
USING Xunit
USING Check := Xunit.Assert

#include "FoxProSql.xh"

BEGIN NAMESPACE XSharp.EmbeddedSQL.Tests
    PUBLIC CLASS SqlGroupExpressionTests
        PRIVATE STATIC METHOD WithRows(disabled AS LOGIC, work AS Action) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR grpnames (cname C(1), qty I)
                INSERT INTO grpnames VALUES ("A", 1)
                INSERT INTO grpnames VALUES ("A", 2)
                INSERT INTO grpnames VALUES ("B", 1)
                work:Invoke()
            }, disabled)
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD GroupSlots(disabled AS LOGIC) AS VOID
            WithRows(disabled, { =>
                // VFP accepts aliases and ordinals. X# also supports expressions in GROUP BY.
                FOREACH VAR key IN <STRING>{"suffix", "1", "T.CNAME+'a'", "(cname + 'a')", e"cname+\"a\"", "cname+N'a'"}
                    VAR sql := "SELECT t.cname + 'a' AS suffix, COUNT(*) AS hits FROM grpnames t GROUP BY " + key + ;
                        " HAVING (cname+'a') == 'Aa' ORDER BY T.CNAME+'a' INTO CURSOR grpout"
                    __SqlSelect(sql)
                    VerifyTable(1, sql, TRUE, {{"Aa", 2}})
                NEXT
                __SqlSelect("SELECT t.cname + 'a' AS lowerkey, t.cname + 'A' AS upperkey, COUNT(*) AS hits " + ;
                    "FROM grpnames t GROUP BY 1, 2 ORDER BY 1 INTO CURSOR grpout")
                VerifyTable(2, "Literal case distinguishes group slots", TRUE, {{"Aa","AA",2}, {"Ba","BA",1}})
                __SqlSelect("SELECT t.cname + [b] AS lowerkey, t.cname + [B] AS upperkey, COUNT(*) AS hits " + ;
                    "FROM grpnames t GROUP BY 1, 2 ORDER BY 1 INTO CURSOR grpout")
                VerifyTable(2, "Bracket strings preserve case", TRUE, {{"Ab","AB",2}, {"Bb","BB",1}})
                __SqlSelect("SELECT UPPER(t.cname) AS letter, COUNT(*) AS hits FROM grpnames t " + ;
                    "GROUP BY upper( CNAME ) ORDER BY 1 INTO CURSOR grpout")
                VerifyTable(2, "Bound function arguments", TRUE, {{"A",2}, {"B",1}})
                __SqlSelect("SELECT (qty + 1) * 2 AS bucket, COUNT(*) AS hits FROM grpnames t " + ;
                    e"GROUP BY (\tT.QTY\r\n+\n1\r)\r\n*\r2 HAVING (qty+1)*2 > 0 ORDER BY (QTY+1)*2 INTO CURSOR grpout")
                VerifyTable(2, "Whitespace between arithmetic tokens", TRUE, {{4,2}, {6,1}})
            })
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD Predicates(disabled AS LOGIC) AS VOID
            WithRows(disabled, { =>
                FOREACH VAR predicate IN <STRING>{"qty IN (1,2)", "qty BETWEEN 1 AND 2", "qty IS NOT NULL", ;
                        "qty >= 1", "cname LIKE '%'"}
                    VAR sql := "SELECT " + predicate + " AS validrow, COUNT(*) AS hits FROM grpnames t GROUP BY " + ;
                        predicate:Replace("qty", "t.qty"):Replace("cname", "t.cname") + " INTO CURSOR grpout"
                    __SqlSelect(sql)
                    VerifyTable(1, sql, TRUE, {{TRUE,3}})
                NEXT
                __SqlSelect("SELECT NOT (t.qty # 1) AS isone, COUNT(*) AS hits FROM grpnames t " + ;
                    "GROUP BY !(qty <> 1) ORDER BY 1 INTO CURSOR grpout")
                VerifyTable(2, "Equivalent negation and inequality operators", TRUE, {{FALSE,1}, {TRUE,2}})
            })
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD DifferentExpressions(disabled AS LOGIC) AS VOID
            WithRows(disabled, { =>
                FOREACH VAR query IN <STRING>{ ;
                    "SELECT t.cname + 'A' FROM grpnames t GROUP BY t.cname + 'a'", ;
                    "SELECT t.cname + 'a ' FROM grpnames t GROUP BY t.cname + 'a'", ;
                    "SELECT t.cname + [A] FROM grpnames t GROUP BY t.cname + [a]", ;
                    "SELECT (t.qty + 1) * 2 FROM grpnames t GROUP BY t.qty + 1 * 2", ;
                    "SELECT t.qty = 1 FROM grpnames t GROUP BY t.qty == 1", ;
                    "SELECT t.qty - 1 FROM grpnames t GROUP BY t.qty + 1", ;
                    "SELECT 1 + t.qty FROM grpnames t GROUP BY t.qty + 1", ;
                    "SELECT LOWER(t.cname) FROM grpnames t GROUP BY UPPER(t.cname)", ;
                    "SELECT CAST(t.qty AS N(4)) FROM grpnames t GROUP BY CAST(t.qty AS N(5))", ;
                    "SELECT x.cname FROM grpnames t, grpnames x GROUP BY t.cname", ;
                    "SELECT t.qty FROM grpnames t GROUP BY 2"}
                    VAR failure := Check.ThrowsAny<Error>({ => __SqlSelect(query + " INTO CURSOR grpfail") })
                    Check.Contains("GROUP BY", failure:Message)
                    Check.False(Used("grpfail"))
                NEXT
            })
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD CorrelatedNames(disabled AS LOGIC) AS VOID
            WithRows(disabled, { =>
                CREATE CURSOR grpinner (code C(1))
                INSERT INTO grpinner VALUES ("A")
                __SqlSelect("SELECT t.cname, (SELECT COUNT(*) FROM grpinner i WHERE i.code = t.cname) AS matches, " + ;
                    "(SELECT COUNT(*) FROM grpinner t WHERE t.code = 'A') AS shadowed " + ;
                    "FROM grpnames t GROUP BY (cname) ORDER BY 1 INTO CURSOR grpout")
                VerifyTable(2, "Outer reference and inner alias", TRUE, {{"A",1,1}, {"B",0,1}})
                VAR failure := Check.ThrowsAny<Error>({ => __SqlSelect("SELECT t.qty, " + ;
                    "(SELECT COUNT(*) FROM grpinner i WHERE i.code = t.cname) AS matches " + ;
                    "FROM grpnames t GROUP BY (qty) INTO CURSOR grpfail") })
                Check.Contains("GROUP BY", failure:Message)
                Check.False(Used("grpfail"))
            })
            RETURN
    END CLASS
END NAMESPACE

USING System
USING XSharp.Parsers
USING XSharp.TestSupport
USING Xunit
USING Check := Xunit.Assert

#include "FoxProSql.xh"

BEGIN NAMESPACE XSharp.EmbeddedSQL.Tests
    PUBLIC CLASS SqlLiteralTests
        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD LogicalConstants(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR litrows (id I, flag L NULL)
                INSERT INTO litrows VALUES (1, .T.)
                INSERT INTO litrows VALUES (2, .F.)
                INSERT INTO litrows VALUES (3, .NULL.)
                INDEX ON flag TAG byflag
                SET ORDER TO 0
                SELECT id, TrUe AS yesval, fAlSe AS noval, EMPTY(FaLs) AS nested FROM litrows ;
                    WHERE flag = FALSE INTO CURSOR litout
                VerifyTable(1, "Logical constants and indexed predicate", TRUE, {{2, TRUE, FALSE, TRUE}})

                UPDATE litrows SET flag = FALSE WHERE flag = TRUE
                Check.Equal(1, (INT)_TALLY)
                SELECT a.id, IIF(a.flag, FALSE, TRUE) AS inverted FROM litrows a ;
                    JOIN litrows b ON a.id = b.id AND b.flag = FALS ;
                    WHERE a.id IN (SELECT id FROM litrows WHERE NOT FALSE) ORDER BY a.id INTO CURSOR litout
                VerifyTable(2, "Logical constants in join and subquery", TRUE, {{1, TRUE}, {2, TRUE}})
                SELECT a.id, (SELECT FALS FROM litrows b WHERE b.id = a.id) AS val ;
                    FROM litrows a WHERE a.id = 1 INTO CURSOR litout
                VerifyTable(1, "Correlated logical projection", TRUE, {{1, FALSE}})
                SELECT id AS FALSE FROM litrows ORDER BY FALSE DESC INTO CURSOR litout
                VerifyTable(3, "ORDER BY alias shadows literal", TRUE, {{3}, {2}, {1}})
                DELETE FROM litrows WHERE FALSE
                Check.Equal(0, (INT)_TALLY)

                SELECT FALS AS flagval FROM litrows WHERE FALSE INTO CURSOR litout
                LOCAL ARRAY metadata[1]
                Check.Equal(1, (INT)AFields(metadata))
                Check.Equal("L", (STRING)metadata[1,2])
                Check.Equal(1, (INT)metadata[1,3])
                Check.False((LOGIC)metadata[1,5])
                VerifyTable(0, "Empty logical projection", TRUE)
                FOREACH VAR invalid IN <STRING>{"FAL", "TRUEVALUE", "litrows.FALSE", "m.FALSE"}
                    VAR failure := Check.ThrowsAny<Error>({ => __SqlSelect("SELECT " + invalid + " FROM litrows WHERE FALSE") })
                    Check.Equal(1806u, failure:SubCode)
                NEXT
            }, disabled)
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD LogicalConstantNames(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR litrows (id I)
                INSERT INTO litrows VALUES (1)
                VAR sql := "SELECT FALSE AS val, EMPTY(FALSE) AS nested FROM litrows INTO CURSOR litout"
                __SqlSelect(sql)
                VerifyTable(1, "Unbound name", TRUE, {{FALSE, TRUE}})
                PRIVATE @@FALSE := .T.
                __SqlSelect(sql)
                VerifyTable(1, "Memory variable shadows literal", TRUE, {{TRUE, FALSE}})

                CREATE CURSOR litnames (TRUE L, FALSE L, FALS I)
                INSERT INTO litnames VALUES (.F., .T., 7)
                UPDATE litnames SET FALSE = TRUE
                SELECT FALSE AS val, n.TRUE AS qualified, EMPTY(n->FALSE) AS nested, FALS AS num, m.FALSE AS saved ;
                    FROM litnames n INTO CURSOR litout
                VerifyTable(1, "Fields shadow variables and literals", TRUE, {{FALSE, FALSE, TRUE, 7, TRUE}})
                VAR failure := Check.ThrowsAny<Error>({ => __SqlSelect("SELECT TRUE FROM litnames a, litnames b") })
                Check.Contains("Ambiguous field reference", failure:Message)
            }, disabled)
            RETURN

        PRIVATE STATIC METHOD VerifyLiteral(literal AS STRING, expected AS STRING, indexed := FALSE AS LOGIC) AS VOID
            VAR predicate := IIF(indexed, " WHERE label == " + literal, " WHERE id = 1")
            __SqlSelect("SELECT " + literal + " AS txt FROM litrows" + predicate + " INTO CURSOR litout")
            Check.Equal(1, (INT)RecCount())
            LOCAL ARRAY metadata[1]
            Check.Equal(1, (INT)AFields(metadata))
            Check.Equal("C", (STRING)metadata[1,2])
            Check.Equal(expected:Length, (INT)metadata[1,3])
            Check.Equal(expected, (STRING)FieldGet(1))
            DbCloseArea()
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD LiteralValuesAndWidths(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR litrows (id I, label C(4))
                VAR quoted := e"a\"\"b"
                INSERT INTO litrows VALUES (1, quoted)
                INSERT INTO litrows VALUES (2, "a''b")
                INDEX ON label TAG bylabel
                SET ORDER TO 0

                // VFP 9.0.7423 retains both opposite quotes and reports C(4).
                VerifyLiteral(e"'a\"\"b'", quoted, TRUE)
                VerifyLiteral(e"\"a''b\"", "a''b", TRUE)
                VerifyLiteral("'a''b'", "a'b")
                VerifyLiteral(e"\"a\"\"b\"", e"a\"b")
                VerifyLiteral(e"'a''\"\"b'", e"a'\"\"b")
                VerifyLiteral("''", " ")
                VerifyLiteral("' x '", " x ")
                VerifyLiteral("N'O''Brien'", "O'Brien")
                VerifyLiteral(e"n'a\"\"b'", quoted, TRUE)
            }, disabled)
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD NestedLiteralWidths(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE DATABASE litdb
                CREATE TABLE litrows (id I)
                INSERT INTO litrows VALUES (1)
                VAR text := e"'a\"\"b'"
                Check.True(__SqlCreateView("CREATE VIEW litview AS SELECT " + text + " AS txt FROM litrows"))
                FOREACH VAR source IN <STRING>{"litview", "(SELECT " + text + " AS txt FROM litrows) derived"}
                    __SqlSelect("SELECT txt FROM " + source + " INTO CURSOR litout")
                    Check.Equal(e"a\"\"b", (STRING)FieldGet(1))
                    DbCloseArea()
                NEXT
            }, disabled)
            RETURN

        [Fact];
        PUBLIC METHOD EmptySourceAndInvalidLiterals() AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR litrows (id I)
                __SqlSelect(e"SELECT 'a\"\"b' AS txt, '" + Replicate("x", 255) + "' AS wide FROM litrows INTO CURSOR litout")
                Check.Equal(0, (INT)RecCount())
                LOCAL ARRAY metadata[1]
                Check.Equal(2, (INT)AFields(metadata))
                Check.Equal(4, (INT)metadata[1,3])
                Check.Equal(254, (INT)metadata[2,3])
                FOREACH VAR invalid IN <STRING>{"'missing", e"\"missing", "N'missing"}
                    VAR parser := SQLParser.FromCommand("SELECT " + invalid + " FROM litrows")
                    Check.False(parser:ParseSelectStatement(OUT VAR _))
                NEXT
            }, FALSE)
            RETURN
    END CLASS
END NAMESPACE

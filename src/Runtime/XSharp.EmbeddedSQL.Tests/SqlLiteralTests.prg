USING System
USING XSharp.Parsers
USING XSharp.TestSupport
USING Xunit
USING Check := Xunit.Assert

#include "FoxProSql.xh"

BEGIN NAMESPACE XSharp.EmbeddedSQL.Tests
    PUBLIC CLASS SqlLiteralTests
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

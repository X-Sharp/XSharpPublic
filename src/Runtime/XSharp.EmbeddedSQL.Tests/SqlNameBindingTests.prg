USING System
USING System.Collections.Generic
USING XSharp.Parsers
USING XSharp.TestSupport
USING Xunit
USING Check := Xunit.Assert

#include "FoxProSql.xh"

BEGIN NAMESPACE XSharp.EmbeddedSQL.Tests
    PUBLIC CLASS SqlNameBindingTests
        PRIVATE STATIC METHOD ParseName(column AS STRING) AS SqlNameExpressionContext
            VAR parser := SQLParser.FromCommand("SELECT " + column + " FROM namerows")
            Check.True(parser:ParseSelectStatement(OUT VAR query), column)
            RETURN Check.IsType<SqlNameExpressionContext>(query:SelectList[0])

        [Fact];
        PUBLIC METHOD NestedAndExternalNames() AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR nameparent (id I, qty I)
                CREATE CURSOR namechild (id I)
                CREATE CURSOR nameother (id I, extra I)
                VAR outerMap := Dictionary<STRING,STRING>{StringComparer.OrdinalIgnoreCase}
                outerMap["x"] := "nameparent"
                VAR innerMap := Dictionary<STRING,STRING>{StringComparer.OrdinalIgnoreCase}
                innerMap["x"] := "namechild"
                VAR scope := SqlAliasScope{innerMap, SqlAliasScope{outerMap}}
                VAR localId := ParseName("X.id")
                Check.Equal("namechild->id", localId:ToResolvedString(scope):Trim())
                Check.Equal("namechild", Check.Single(localId:GetTableDependencies(scope)))
                Check.Equal("namechild->id", ParseName("id"):ToResolvedString(scope):Trim())
                VAR parentQty := ParseName("qty")
                Check.True(scope:TryResolveField(parentQty, OUT VAR source, OUT VAR depth))
                Check.Equal("nameparent", source)
                Check.Equal(1, depth)
                Check.Equal("nameparent->qty", parentQty:ToResolvedString(scope):Trim())

                // An external qualifier can be rendered but cannot bind a local SQL field.
                VAR externalName := ParseName("nameother.extra")
                Check.False(scope:TryResolveField(externalName, OUT VAR _, OUT VAR _))
                Check.Equal("nameother->extra", externalName:ToResolvedString(scope):Trim())
                Check.Equal("nameother", Check.Single(externalName:GetTableDependencies(innerMap)))
                Check.Empty(ParseName("extra"):GetTableDependencies(scope))
                Check.Equal("extra", ParseName("extra"):ToResolvedString(scope):Trim())
                Check.Equal("missing.id", ParseName("missing.id"):ToResolvedString(scope):Trim())
                VAR memvarName := ParseName("m.id")
                Check.True(memvarName:IsMemoryVariable(scope))
                Check.Equal("m->id", memvarName:ToResolvedString(scope):Trim())
                outerMap["m"] := "nameparent"
                Check.False(memvarName:IsMemoryVariable(scope))
                Check.Equal("nameparent->id", memvarName:ToResolvedString(scope):Trim())
                Check.Equal("NAMEOTHER", Alias():ToUpperInvariant())
            }, FALSE)
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD SubqueryQualifiers(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR nameparent (id I)
                INSERT INTO nameparent VALUES (1)
                INSERT INTO nameparent VALUES (2)
                CREATE CURSOR namechild (id I)
                INSERT INTO namechild VALUES (2)
                CREATE CURSOR nameother (id I)
                VAR failure := Check.ThrowsAny<Error>({ =>
                    SELECT p.id FROM nameparent p WHERE EXISTS (SELECT nameother.* FROM namechild c) INTO CURSOR nameout
                })
                Check.Contains("Invalid alias specification", failure:Message)
                failure := Check.ThrowsAny<Error>({ =>
                    SELECT p.id FROM nameparent p WHERE EXISTS (SELECT nameother.id FROM namechild c) INTO CURSOR nameout
                })
                Check.Contains("Unknown table alias in subquery", failure:Message)
                SELECT namechild.id FROM nameparent namechild WHERE EXISTS ;
                    (SELECT c.id FROM namechild c WHERE c.id = namechild.id) INTO CURSOR nameout
                VerifyTable(1, "The explicit outer alias wins over the inner table name", TRUE, {{2}})
            }, disabled)
            RETURN

        [Fact];
        PUBLIC METHOD AmbiguousNames() AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR nameleft (id I)
                CREATE CURSOR nameright (id I)
                VAR aliases := Dictionary<STRING,STRING>{StringComparer.OrdinalIgnoreCase}
                aliases["l"] := "nameleft"
                aliases["r"] := "nameright"
                VAR scope := SqlAliasScope{aliases}
                VAR column := ParseName("id")
                FOREACH VAR mapping IN <IDictionary<STRING,STRING>>{aliases, scope}
                    VAR matches := column:GetTableDependencies(mapping)
                    Check.Equal(2, matches:Count)
                    Check.Contains("nameleft", matches)
                    Check.Contains("nameright", matches)
                    VAR failure := Check.ThrowsAny<Error>({ => column:ToResolvedString(mapping) })
                    Check.Contains("Ambiguous field reference", failure:Message)
                NEXT
                // A flat alias map counts entries. Lexical resolution counts work areas.
                aliases["r"] := "nameleft"
                Check.Equal(2, column:GetTableDependencies(aliases):Count)
                Check.ThrowsAny<Error>({ => column:ToResolvedString(aliases) })
                Check.Equal("nameleft", Check.Single(column:GetTableDependencies(scope)))
                Check.Equal("nameleft->id", column:ToResolvedString(scope):Trim())
            }, FALSE)
            RETURN
    END CLASS
END NAMESPACE

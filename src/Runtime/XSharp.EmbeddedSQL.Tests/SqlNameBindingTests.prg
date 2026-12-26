USING System
USING System.Collections.Generic
USING XSharp.Parsers
USING XSharp.TestSupport
USING XSharp.VFP
USING Xunit
USING Check := Xunit.Assert

#include "FoxProSql.xh"

BEGIN NAMESPACE XSharp.EmbeddedSQL.Tests
    PUBLIC CLASS SqlNameBindingTests
        PRIVATE STATIC METHOD ParseName(column AS STRING) AS SqlNameExpressionContext
            VAR parser := SQLParser.FromCommand("SELECT " + column + " FROM namerows")
            Check.True(parser:ParseSelectStatement(OUT VAR query), column)
            RETURN Check.IsType<SqlNameExpressionContext>(query:SelectList[0])

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD WildcardSourceIdentity(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR nb_left (id I)
                INSERT INTO nb_left VALUES (1)
                CREATE CURSOR nb_right (id I)
                INSERT INTO nb_right VALUES (9)
                SELECT a.*, a.id AS explicitId, nb_left.* FROM nb_left a, nb_right nb_left INTO CURSOR nb_out
                VerifyTable(1, "Alias shadows a physical table name", TRUE, {{1,1,9}})
                SELECT * FROM nb_left a, nb_right nb_left INTO CURSOR nb_out
                VerifyTable(1, "Unqualified wildcard preserves both sources", TRUE, {{1,9}})
            }, disabled)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD CorrelatedPhysicalNames(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR nb_rows (id I, grp I)
                INSERT INTO nb_rows VALUES (1, 1)
                INSERT INTO nb_rows VALUES (2, 1)
                INSERT INTO nb_rows VALUES (3, 2)
                VAR inner := " FROM nb_rows q WHERE q.id=1 AND q.grp=p.grp)"
                VAR sql := "SELECT p.id, (SELECT COUNT(*)" + inner + " AS hits, (SELECT q.id" + inner + ;
                    " AS item FROM nb_rows p ORDER BY 1 INTO CURSOR nb_out"
                VAR query := FoxEmbeddedSQL.ParseSqlSelect(sql)
                FOR VAR pass := 1 TO 2
                    DbSelectArea("nb_rows")
                    DbGoTo(pass)
                    FoxEmbeddedSQL.ExecuteSelect(query)
                    VerifyTable(3, "Explicit alias survives a separate reader", TRUE, {{1,1,1}, {2,1,1}, {3,0,NULL}})
                    Check.Equal(1, RuntimeState.Workareas:OpenAliases:Count)
                    SELECT p.id, (SELECT COUNT(*) FROM nb_rows q WHERE nb_rows.id=1 AND q.grp=p.grp) AS hits ;
                        FROM nb_rows p ORDER BY 1 INTO CURSOR nb_out
                    VAR hits := IIF(pass == 1, 2, 0)
                    VerifyTable(3, "Physical name is independent of both readers", TRUE, {{1,hits},{2,hits},{3,hits/2}})
                NEXT
                FOREACH VAR predicate IN <STRING>{"EXISTS", "p.grp IN"}
                    __SqlSelect("SELECT p.id FROM nb_rows p WHERE " + predicate + " (SELECT q.id" + inner + ;
                        " ORDER BY 1 INTO CURSOR nb_out")
                    VerifyTable(2, predicate, TRUE, {{1}, {2}})
                NEXT
                SELECT p.id, (SELECT COUNT(*) FROM nb_rows q WHERE q.grp=p.grp AND EXISTS ;
                    (SELECT r.id FROM nb_rows r WHERE r.id=1 AND r.grp=q.grp)) AS hits ;
                    FROM nb_rows p ORDER BY 1 INTO CURSOR nb_out
                VerifyTable(3, "The innermost of three readers uses its own alias", TRUE, {{1,2}, {2,2}, {3,0}})
                SELECT p.grp, (SELECT COUNT(*) FROM nb_rows q WHERE q.id=1 AND q.grp=p.grp) AS hits, ;
                    SUM((SELECT SUM(q.id) FROM nb_rows q WHERE q.id=1 AND q.grp=p.grp)) AS total ;
                    FROM nb_rows p GROUP BY p.grp ORDER BY 1 INTO CURSOR nb_out
                VerifyTable(2, "Grouped output and aggregate inputs use the same source", TRUE, {{1,1,2}, {2,0,NULL}})

                SELECT nb_rows.id, (SELECT COUNT(*) FROM nb_rows q WHERE nb_rows.id=q.grp AND q.grp=nb_rows.grp) AS hits ;
                    FROM nb_rows ORDER BY 1 INTO CURSOR nb_out
                VerifyTable(3, "An outer alias wins over an inner physical name", TRUE, {{1,2}, {2,0}, {3,0}})
            }, disabled)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD FieldsBeforeAliases(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR nb_sales (id I, qty I)
                CREATE CURSOR nb_out (marker I)
                INSERT INTO nb_out VALUES (77)
                DbSelectArea("nb_sales")
                FOR VAR pass := 1 TO 2
                    IF pass == 2
                        INSERT INTO nb_sales VALUES (1, 30)
                        INSERT INTO nb_sales VALUES (2, 20)
                        INSERT INTO nb_sales VALUES (3, 10)
                    ENDIF
                    VAR failure := Check.ThrowsAny<Error>({ =>
                        SELECT s.id AS qty, COUNT(*) AS hits FROM nb_sales s GROUP BY qty INTO CURSOR nb_out
                    })
                    Check.Equal(1807u, failure:SubCode)
                    failure := Check.ThrowsAny<Error>({ =>
                        SELECT s.id, COUNT(*) AS qty FROM nb_sales s GROUP BY s.id HAVING qty>1 INTO CURSOR nb_out
                    })
                    Check.Equal(1803u, failure:SubCode)
                NEXT
                DbSelectArea("nb_out")
                VerifyTable(1, "Invalid grouping preserves the old result", TRUE, {{77}})
                FOR VAR pass := 1 TO 2
                    IF pass == 2
                        DbSelectArea("nb_sales")
                        Check.True(DbCreateOrder("byqty",, "qty"))
                        OrdSetFocus(0)
                    ENDIF
                    SELECT TOP 1 s.id AS qty, s.qty AS other FROM nb_sales s ORDER BY qty INTO CURSOR nb_out
                    VerifyTable(1, "The source field drives ordered TOP", TRUE, {{3,10}})
                NEXT
                SELECT s.id AS qty, s.qty AS other FROM nb_sales s GROUP BY s.id,s.qty ;
                    HAVING qty>15 ORDER BY qty INTO CURSOR nb_out
                VerifyTable(2, "HAVING and ORDER BY bind to the local field", TRUE, {{2,20}, {1,30}})
                SELECT s.id AS qty, s.qty AS other FROM nb_sales s ORDER BY 1 INTO CURSOR nb_out
                VerifyTable(3, "Ordinals still name projections", TRUE, {{1,30}, {2,20}, {3,10}})
                SELECT s.id AS qty, s.qty AS other FROM nb_sales s WHERE s.id!=2 ;
                    UNION ALL SELECT s.id, s.qty FROM nb_sales s WHERE s.id=2 ORDER BY qty INTO CURSOR nb_out
                VerifyTable(3, "UNION orders by its output column", TRUE, {{1,30}, {2,20}, {3,10}})
            }, disabled)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD ProjectionNamesAndOrdinals(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR nb_rows (id I, grp I, notes M)
                INSERT INTO nb_rows (id, grp) VALUES (1, 2)
                INSERT INTO nb_rows (id, grp) VALUES (1, 3)
                INSERT INTO nb_rows (id, grp) VALUES (2, 4)
                SELECT a.id AS grp, COUNT(*) AS hits FROM nb_rows a GROUP BY a.id, a.grp ORDER BY grp INTO CURSOR nb_out
                VerifyTable(3, "Qualified keys ignore conflicting aliases", TRUE, {{1,1},{1,1},{2,1}})
                FOREACH VAR item IN <STRING>{"1", "k", "(k)"}
                    __SqlSelect("SELECT a.id + 1 AS k, COUNT(*) AS hits FROM nb_rows a GROUP BY " + item + ;
                        " ORDER BY " + item + " DESC INTO CURSOR nb_out")
                    VerifyTable(2, "Group and order alias or ordinal", TRUE, {{3,1},{2,2}})
                NEXT
                FOREACH VAR query IN <STRING>{ ;
                    "SELECT id+1 AS id, COUNT(*) FROM nb_rows GROUP BY grp", ;
                    "SELECT b+1 AS a, a+1 AS b, COUNT(*) FROM nb_rows GROUP BY grp", ;
                    "SELECT COUNT(*) FROM nb_rows GROUP BY (notes)", ;
                    "SELECT COUNT(*) FROM nb_rows GROUP BY 0", ;
                    "SELECT COUNT(*) FROM nb_rows GROUP BY grp ORDER BY 2", ;
                    "SELECT id AS k FROM nb_rows UNION SELECT grp FROM nb_rows ORDER BY missing.k"}
                    Check.ThrowsAny<Error>({ => __SqlSelect(query + " INTO CURSOR nb_out") })
                NEXT
            }, disabled)
            RETURN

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
                SELECT p.id FROM nameparent p WHERE EXISTS (SELECT nameother.id FROM namechild c) INTO CURSOR nameout
                VerifyTable(2, "Open work area in EXISTS projection", TRUE, {{1},{2}})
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

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD RejectMissingColumnsBeforeExecution(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR nb_orders (oid I, hit I)
                CREATE CURSOR nb_allowed (aid I)
                CREATE CURSOR nb_keep (marker I)
                INSERT INTO nb_keep VALUES (77)
                FOR VAR pass := 1 TO 2
                    IF pass == 2
                        INSERT INTO nb_orders VALUES (1,0)
                        INSERT INTO nb_orders VALUES (2,0)
                        INSERT INTO nb_allowed VALUES (2)
                    ENDIF
                    FOREACH VAR clause IN <STRING>{"absent FROM nb_orders WHERE oid=0", ;
                        "o.absent FROM nb_orders o WHERE o.oid=0", "COUNT(absent) FROM nb_orders", ;
                        "oid FROM nb_orders WHERE .T. OR absent=1", "IIF(.T.,oid,absent) FROM nb_orders", ;
                        "oid FROM nb_orders JOIN nb_allowed ON oid=nb_allowed.absent", ;
                        "oid FROM nb_orders ORDER BY absent", "COUNT(*) FROM nb_orders GROUP BY absent"}
                        VAR failure := Check.ThrowsAny<Error>({ => __SqlSelect("SELECT " + clause + " INTO CURSOR nb_keep") })
                        Check.Equal(1806u, failure:SubCode)
                    NEXT
                    _TALLY := 77
                    VAR rejected := Check.ThrowsAny<Error>({ =>
                        UPDATE nb_orders SET hit=1 WHERE oid=1 OR nb_orders.absent=3
                    })
                    Check.Equal(1806u, rejected:SubCode)
                    rejected := Check.ThrowsAny<Error>({ =>
                        UPDATE nb_orders SET hit=IIF(oid=1,7,absent)
                    })
                    Check.Equal(1806u, rejected:SubCode)
                    rejected := Check.ThrowsAny<Error>({ =>
                        DELETE FROM nb_orders WHERE oid=1 OR absent=3
                    })
                    Check.Equal(1806u, rejected:SubCode)
                    Check.Equal(77, (INT)_TALLY)
                NEXT
                DbSelectArea("nb_keep")
                VerifyTable(1, "Missing source columns preserve the destination", TRUE, {{77}})
                SELECT oid,hit,DELETED() AS gone FROM nb_orders ORDER BY oid INTO CURSOR nb_check
                VerifyTable(2, "No partial writes", TRUE, {{1,0,FALSE},{2,0,FALSE}})
                LOCAL wanted := 2 AS INT
                UPDATE nb_orders SET hit=1 WHERE oid=wanted
                Check.Equal(2, wanted)
                Check.Equal(1, (INT)_TALLY)
            }, disabled)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD SubqueryColumnScopes(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR nb_orders (oid I, amt I, hit I)
                INSERT INTO nb_orders VALUES (1,10,0)
                INSERT INTO nb_orders VALUES (2,20,0)
                CREATE CURSOR nb_keys (aid I, threshold I)
                INSERT INTO nb_keys VALUES (2,12)
                FOREACH VAR predicate IN <STRING>{"o.oid IN", "o.oid = ANY", "o.oid =", "EXISTS"}
                    VAR failure := Check.ThrowsAny<Error>({ => __SqlSelect("SELECT o.oid FROM nb_orders o WHERE " + ;
                        predicate + " (SELECT oid FROM nb_keys a WHERE a.aid=o.oid) INTO CURSOR nb_out") })
                    Check.Equal(1806u, failure:SubCode)
                NEXT
                VAR rejected := Check.ThrowsAny<Error>({ =>
                    SELECT o.oid FROM nb_orders o WHERE o.oid IN (SELECT o.oid FROM nb_keys a)
                })
                Check.Equal(13u, rejected:SubCode)
                rejected := Check.ThrowsAny<Error>({ =>
                    UPDATE nb_orders SET hit=1 WHERE oid IN (SELECT oid FROM nb_keys)
                })
                Check.Equal(1806u, rejected:SubCode)
                rejected := Check.ThrowsAny<Error>({ =>
                    DELETE FROM nb_orders WHERE oid IN (SELECT aid FROM nb_keys UNION ALL SELECT oid FROM nb_keys)
                })
                Check.Equal(1806u, rejected:SubCode)
                FOREACH VAR term IN <STRING>{"o.amt>10", "amt>10", "a.aid=o.oid+1", "a.aid=ABS(o.oid)", ;
                        "a.aid=o.oid OR a.threshold=1", "a.aid+o.oid>1", "a.aid=o.oid AND (o.amt>10)", ;
                        "o.amt IS NOT NULL OR a.aid=1"}
                    rejected := Check.ThrowsAny<Error>({ => __SqlSelect("SELECT o.oid FROM nb_orders o WHERE " + ;
                        "EXISTS (SELECT 1 FROM nb_keys a WHERE " + term + ") INTO CURSOR nb_out") })
                    Check.Equal(1801u, rejected:SubCode)
                NEXT
                SELECT oid, hit, DELETED() AS gone FROM nb_orders ORDER BY oid INTO CURSOR nb_out
                VerifyTable(2, "Invalid correlation leaves both rows intact", TRUE, {{1,0,FALSE},{2,0,FALSE}})
                SELECT o.oid FROM nb_orders o WHERE o.amt>10 AND EXISTS ;
                    (SELECT 1 FROM nb_keys a WHERE aid=oid AND a.threshold<o.amt) INTO CURSOR nb_out
                VerifyTable(1, "Local and outer fields can be compared", TRUE, {{2}})
                SELECT o.oid FROM nb_orders o WHERE oid IN (SELECT aid AS oid FROM nb_keys) INTO CURSOR nb_out
                VerifyTable(1, "Local projection with a shadowing alias", TRUE, {{2}})
            }, disabled)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD StatementWorkAreaNames(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR nb_orders (oid I, amt I)
                INSERT INTO nb_orders VALUES (1,10)
                INSERT INTO nb_orders VALUES (2,20)
                CREATE CURSOR nb_keys (aid I, threshold I)
                INSERT INTO nb_keys VALUES (2,12)
                VAR query := FoxEmbeddedSQL.ParseSqlSelect("SELECT o.oid, nb_orders.amt FROM nb_orders o ORDER BY 1 INTO CURSOR nb_out")
                FOR VAR pass := 1 TO 2
                    DbSelectArea("nb_orders")
                    DbGoTo(pass)
                    FoxEmbeddedSQL.ExecuteSelect(query)
                    VerifyTable(2, "Physical qualifier uses the starting record", TRUE, {{1,pass*10},{2,pass*10}})
                    SELECT oid FROM nb_orders WHERE oid IN (SELECT nb_orders.oid FROM nb_keys) INTO CURSOR nb_out
                    VerifyTable(1, "Projected work area is independent", TRUE, {{pass}})
                    SELECT o.oid FROM nb_orders o WHERE EXISTS (SELECT 1 FROM nb_keys WHERE aid=nb_orders.oid) INTO CURSOR nb_out
                    Check.Equal(IIF(pass == 1, 0, 2), (INT)_TALLY)
                NEXT
                SELECT oid FROM nb_orders WHERE EXISTS (SELECT 1 FROM nb_keys WHERE aid=nb_orders.oid) INTO CURSOR nb_out
                VerifyTable(1, "Unaliased WHERE correlation", TRUE, {{2}})
                FOREACH VAR predicate IN <STRING>{"oid IN (SELECT nb_orders.oid FROM nb_keys)", ;
                    "EXISTS (SELECT nb_orders.amt FROM nb_keys)", ;
                    "oid IN (SELECT aid FROM nb_keys GROUP BY aid HAVING nb_orders.amt>0)"}
                    Check.Equal(1806u, Check.ThrowsAny<Error>({ => __SqlUpdate("UPDATE nb_orders SET amt=99 WHERE " + predicate) }):SubCode)
                    Check.Equal(1806u, Check.ThrowsAny<Error>({ => __SqlDelete("DELETE FROM nb_orders WHERE " + predicate) }):SubCode)
                NEXT
                Check.Equal(1806u, Check.ThrowsAny<Error>({ => __SqlUpdate("UPDATE nb_orders SET amt=(SELECT nb_orders.oid FROM nb_keys)") }):SubCode)
                Check.Equal(1806u, Check.ThrowsAny<Error>({ => __SqlUpdate("UPDATE o SET amt=99 FROM nb_orders o WHERE nb_orders.oid=1") }):SubCode)
                Check.Equal(13u, Check.ThrowsAny<Error>({ => __SqlSelect("SELECT ghost.amt FROM nb_orders") }):SubCode)
                SELECT oid,amt,DELETED() AS gone FROM nb_orders ORDER BY oid INTO CURSOR nb_out
                VerifyTable(2, "Rejected references leave the target intact", TRUE, {{1,10,FALSE},{2,20,FALSE}})
                UPDATE o SET amt=nb_keys.threshold FROM nb_orders o WHERE o.oid=1
                SELECT oid,amt FROM nb_orders ORDER BY oid INTO CURSOR nb_out
                VerifyTable(2, "External alias remains visible", TRUE, {{1,12},{2,20}})
                INSERT INTO nb_keys VALUES (1,11)
                DbSelectArea("nb_keys")
                DbGoTop()
                UPDATE nb_orders SET amt=nb_keys.threshold FROM nb_orders,nb_keys k WHERE oid=k.aid
                SELECT oid,amt FROM nb_orders ORDER BY oid INTO CURSOR nb_out
                VerifyTable(2, "Aliased secondary source keeps the original position", TRUE, {{1,12},{2,12}})
            }, disabled)
            RETURN
    END CLASS
END NAMESPACE

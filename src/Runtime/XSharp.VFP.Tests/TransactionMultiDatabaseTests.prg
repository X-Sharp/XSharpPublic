USING XSharp.TestSupport
USING System
USING System.Collections.Generic
USING System.IO
USING XSharp.RDD
USING XSharp.RDD.Enums
USING Xunit
USING XunitAssert := Xunit.Assert

#include "FoxProSql.xh"

BEGIN NAMESPACE XSharp.VFP.Tests


    [Xunit.Trait("Suite", "EmbeddedSQL")];
    PUBLIC CLASS TransactionMultiDatabaseTests

        PRIVATE STATIC METHOD CreateCatalog(root AS STRING, name AS STRING) AS VOID
            VAR folder := Path.Combine(root, name)
            System.IO.Directory.CreateDirectory(folder)
            SetDefault(folder)
            TRY
                VAR catalog := Path.Combine(folder, name + ".dbc")
                XunitAssert.True(Dbc.Create(catalog))
                XunitAssert.True(Dbc.Open(catalog, FALSE, FALSE, FALSE))
                Dbc.Select(name)
                CREATE TABLE products (id I PRIMARY KEY, note M, amount I NULL, serial I AUTOINC)
                INDEX ON amount TAG amount
                INSERT INTO products (id, note, amount) VALUES (1, "initial", 10)
                DbCloseArea("products")
            FINALLY
                SetDefault(root)
            END TRY
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD RelatedTablesUseTheirOwnCatalog(conflict AS LOGIC) AS VOID
            TransactionIntegrityTests.RunStorageModes({ =>
                VAR root := Environment.CurrentDirectory
                FOR VAR index := 1 TO 2
                    VAR folder := Path.Combine(root, "db" + index:ToString())
                    System.IO.Directory.CreateDirectory(folder)
                    SetDefault(folder)
                    TRY
                        TransactionTests.CreateRiPair("db" + index:ToString())
                    FINALLY
                        SetDefault(root)
                    END TRY
                NEXT
                VAR first := Path.Combine(root, "db1", "ri_child.dbf")
                VAR second := Path.Combine(root, "db2", "ri_child.dbf")
                XunitAssert.True(DbUseArea(TRUE, "DBFVFP", first, "first_child", TRUE, FALSE))
                XunitAssert.True(DbUseArea(TRUE, "DBFVFP", second, "second_child", TRUE, FALSE))
                BEGIN TRANSACTION
                    INSERT INTO first_child VALUES (1, "one")
                    INSERT INTO second_child VALUES (1, "two")
                VAR owner := RuntimeState.DataSession
                VAR concurrentWriter := DataSession{"RI change"}
                TRY
                    RuntimeState.SetDataSession(concurrentWriter)
                    VAR parent := Path.Combine(root, IIF(conflict, "db2", "db1"), "ri_parent.dbf")
                    XunitAssert.True(DbUseArea(TRUE, "DBFVFP", parent, "ri_parent", TRUE, FALSE))
                    DELETE FROM ri_parent WHERE id = "two"
                FINALLY
                    concurrentWriter:CloseAll()
                    RuntimeState.SetDataSession(owner)
                END TRY
                IF conflict
                    VAR failure := XunitAssert.ThrowsAny<Error>({ => DbTransactionManager.EndTransaction() })
                    XunitAssert.Equal(1539u, failure:SubCode)
                ELSE
                    END TRANSACTION
                ENDIF
                XunitAssert.Equal(0, TxnLevel())
                CLOSE DATABASES ALL
                XunitAssert.True(DbUseArea(TRUE, "DBFVFP", first, "first_child", FALSE, FALSE))
                XunitAssert.True(DbUseArea(TRUE, "DBFVFP", second, "second_child", FALSE, FALSE))
                XunitAssert.Equal(IIF(conflict, 0, 1), (INT)RecCount("first_child"))
                XunitAssert.Equal(IIF(conflict, 0, 1), (INT)RecCount("second_child"))
            }, FALSE)
            RETURN

        PRIVATE STATIC METHOD OpenProducts(root AS STRING) AS VOID
            XunitAssert.True(DbUseArea(TRUE, "DBFVFP", Path.Combine(root, "sales", "products.dbf"), "sold", TRUE, FALSE))
            XunitAssert.True(DbUseArea(TRUE, "DBFVFP", Path.Combine(root, "inventory", "products.dbf"), "stock", TRUE, FALSE))
            XunitAssert.True(IsTransactable("sold"))
            XunitAssert.True(IsTransactable("stock"))
            RETURN

        PRIVATE STATIC METHOD CheckProduct(area AS STRING, key AS INT, note AS STRING) AS VOID
            DbSelectArea(area)
            XunitAssert.True(Seek(key, area, "id"))
            XunitAssert.Equal(note, (STRING)FieldGet(2))
            XunitAssert.Equal(1, (INT)RecNo())
            XunitAssert.True(Seek(key * 10, area, "amount"))
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD MixedParticipantsAcrossCatalogs(publish AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                VAR root := Environment.CurrentDirectory
                CreateCatalog(root, "sales")
                CreateCatalog(root, "inventory")
                CLOSE DATABASES ALL
                CREATE TABLE audit_log FREE (id I)
                CREATE TABLE ordinary FREE (id I)
                CREATE CURSOR staged (id I)
                XunitAssert.True(MakeTransactable("staged"))
                XunitAssert.True(MakeTransactable("audit_log"))
                XunitAssert.False(IsTransactable("ordinary"))
                BEGIN TRANSACTION
                    XunitAssert.True(Dbc.Open(Path.Combine(root, "sales", "sales.dbc"), FALSE, FALSE, FALSE))
                    XunitAssert.True(Dbc.Open(Path.Combine(root, "inventory", "inventory.dbc"), FALSE, FALSE, FALSE))
                    OpenProducts(root)
                    Dbc.Select("sales")
                    UPDATE sold SET id = 2, amount = 20, note = "sales" WHERE id = 1
                    XunitAssert.True(DbUseArea(TRUE, "DBFVFP", Path.Combine(root, "sales", "products.dbf"), "again_sold", TRUE, FALSE))
                    CheckProduct("again_sold", 2, "sales")
                    BEGIN TRANSACTION
                        Dbc.Select("inventory")
                        UPDATE stock SET id = 3, amount = 30, note = "stock" WHERE id = 1
                        INSERT INTO audit_log VALUES (2)
                        INSERT INTO staged VALUES (2)
                        INSERT INTO ordinary VALUES (2)
                        BEGIN TRANSACTION
                            UPDATE sold SET id = 5, note = "undo" WHERE id = 2
                            UPDATE stock SET id = 6, amount = NULL WHERE id = 3
                            INSERT INTO audit_log VALUES (3)
                            BEGIN TRANSACTION
                                INSERT INTO stock (id, note, amount) VALUES (7, "extra", 70)
                                BEGIN TRANSACTION
                                    UPDATE sold SET amount = 50 WHERE id = 5
                                    XunitAssert.Equal(5, TxnLevel())
                                END TRANSACTION
                            END TRANSACTION
                        ROLLBACK
                        CheckProduct("sold", 2, "sales")
                        CheckProduct("stock", 3, "stock")
                        XunitAssert.Equal(1, (INT)RecCount("stock"))
                        XunitAssert.True(DbCloseArea("sold"))
                        XunitAssert.True(DbCloseArea("again_sold"))
                        XunitAssert.True(DbUseArea(TRUE, "DBFVFP", Path.Combine(root, "sales", "products.dbf"), "sold", TRUE, FALSE))
                    END TRANSACTION
                    XunitAssert.Equal(1, TxnLevel())
                    VAR session := RuntimeState.DataSession
                    VAR reader := DataSession{"multi observer"}
                    TRY
                        RuntimeState.SetDataSession(reader)
                        OpenProducts(root)
                        XunitAssert.Equal(0, TxnLevel())
                        CheckProduct("sold", 1, "initial")
                        CheckProduct("stock", 1, "initial")
                    FINALLY
                        reader:CloseAll()
                        RuntimeState.SetDataSession(session)
                    END TRY
                IF publish
                    END TRANSACTION
                ELSE
                    ROLLBACK
                ENDIF
                XunitAssert.Equal(IIF(publish, 1, 0), (INT)RecCount("staged"))
                CLOSE DATABASES ALL
                OpenProducts(root)
                CheckProduct("sold", IIF(publish, 2, 1), IIF(publish, "sales", "initial"))
                CheckProduct("stock", IIF(publish, 3, 1), IIF(publish, "stock", "initial"))
                XunitAssert.False(Seek(7, "stock", "id"))
                // The nested insert consumed the inventory sequence only.
                INSERT INTO stock (id, note, amount) VALUES (8, "inventory", 80)
                DbSelectArea("stock")
                XunitAssert.True(Seek(8, "stock", "id"))
                XunitAssert.Equal(3, (INT)FieldGet(4))
                INSERT INTO sold (id, note, amount) VALUES (8, "sales", 80)
                DbSelectArea("sold")
                XunitAssert.True(Seek(8, "sold", "id"))
                XunitAssert.Equal(2, (INT)FieldGet(4))
                DbUseArea(TRUE, "DBFVFP", Path.Combine(root, "audit_log.dbf"), "audit_log", TRUE, FALSE)
                XunitAssert.Equal(IIF(publish, 1, 0), (INT)RecCount())
                DbUseArea(TRUE, "DBFVFP", Path.Combine(root, "ordinary.dbf"), "ordinary", TRUE, FALSE)
                XunitAssert.Equal(1, (INT)RecCount())
            }, FALSE)
            RETURN

        [Theory, InlineData("audit_log.dbf"), InlineData("inventory"), InlineData("sales")];
        PUBLIC METHOD PublicationFailureRestoresEveryCatalog(failPath AS STRING) AS VOID
            RunInEmbeddedSqlScope({ =>
                VAR root := Environment.CurrentDirectory
                CreateCatalog(root, "sales")
                CreateCatalog(root, "inventory")
                CREATE TABLE audit_log FREE (id I)
                XunitAssert.True(MakeTransactable("audit_log"))
                OpenProducts(root)
                BEGIN TRANSACTION
                    UPDATE sold SET id = 2, amount = 20, note = "changed" WHERE id = 1
                    UPDATE stock SET id = 3, amount = 30, note = "changed" WHERE id = 1
                    INSERT INTO audit_log VALUES (3)
                USING VAR fault := TransactionFault{"dbf.flush", failPath}
                XunitAssert.ThrowsAny<IOException>({ => DbTransactionManager.EndTransaction() })
                XunitAssert.Equal(DbTransactionOutcome.RolledBack, DbTransactionManager.LastOutcome)
                CLOSE DATABASES ALL
                OpenProducts(root)
                CheckProduct("sold", 1, "initial")
                CheckProduct("stock", 1, "initial")
                DbUseArea(TRUE, "DBFVFP", Path.Combine(root, "audit_log.dbf"), "audit_log", TRUE, FALSE)
                XunitAssert.Equal(0, (INT)RecCount())
            }, FALSE)
            RETURN
    END CLASS

END NAMESPACE

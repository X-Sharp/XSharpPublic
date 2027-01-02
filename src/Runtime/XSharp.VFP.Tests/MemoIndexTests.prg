//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING Xunit
USING Check := Xunit.Assert
#include "FoxProSql.xh"

BEGIN NAMESPACE XSharp.VFP.Tests

[Trait("Suite", "EmbeddedSQL")];
CLASS MemoIndexTests
    PRIVATE STATIC METHOD CheckMemoKeys() AS VOID
        Check.Equal(12, (INT)DbOrderInfo(DBOI_KEYSIZE, NIL, "bymemo"))
        Check.Equal(15, (INT)DbOrderInfo(DBOI_KEYSIZE, NIL, "byparts"))
        Check.True(Seek("abcd123456al", "edits", "bymemo"))
        Check.Equal("abcd123456alpha", (STRING)FieldGet(1))
        Check.True(Seek("ABCD123456BR:vo", "edits", "byparts"))
        Check.Equal("abcd123456bravo", (STRING)FieldGet(1))
        Check.False(Seek("abcd123456zz", "edits", "bymemo"))

    [Theory, InlineData(4, FALSE), InlineData(10, TRUE)];
    METHOD MemoExpressionWidths(pointerWidth AS INT, shortRow AS LOGIC) AS VOID
        RunInEmbeddedSqlScope({ =>
            Check.True(DbCreate("edits.dbf", {{"NOTE", "M", pointerWidth, 0}}, "DBFVFP", TRUE, "edits"))
            Check.Equal(pointerWidth, (INT)DbFieldInfo(DBS_LEN, 1))
            IF shortRow
                INSERT INTO edits VALUES ("a")
            ENDIF
            INDEX ON LEFT(note, 12) TAG bymemo
            INDEX ON UPPER(LEFT(ALLTRIM(note), 12)) + ":" + RIGHT(note, 2) TAG byparts
            INSERT INTO edits VALUES ("abcd123456alpha")
            INSERT INTO edits VALUES ("abcd123456bravo")
            CheckMemoKeys()
            USE
            USE edits EXCLUSIVE
            CheckMemoKeys()
        }, FALSE)

    [Theory, InlineData(TRUE), InlineData(FALSE)];
    METHOD MemoDuplicateKeys(candidateKey AS LOGIC) AS VOID
        RunInEmbeddedSqlScope({ =>
            CREATE TABLE edits FREE (note M)
            INSERT INTO edits VALUES ("abcd123456alpha")
            INSERT INTO edits VALUES ("abcd123456bravo")
            IF candidateKey
                INDEX ON LEFT(note, 12) TAG bymemo CANDIDATE
                Check.Equal(1884u, Check.ThrowsAny<Error>((Action){ =>
                    INSERT INTO edits VALUES ("abcd123456alike")
                }):SubCode)
                Check.Equal(2, (INT)RecCount())
            ELSE
                INSERT INTO edits VALUES ("abcd123456alike")
                INDEX ON LEFT(note, 12) TAG bymemo UNIQUE
                Check.Equal(3, (INT)RecCount())
            ENDIF
            SET ORDER TO TAG bymemo
            Check.True(DbSeek("abcd123456al"))
            Check.Equal(1, RecNo())
            SKIP
            Check.Equal(2, RecNo())
            SKIP
            Check.True(Eof())
        }, FALSE)

    [Fact];
    METHOD MemoKeyWidthLimit() AS VOID
        RunInEmbeddedSqlScope({ =>
            CREATE TABLE edits FREE (note M, detail M NULL)
            INDEX ON LEFT(note, 240) TAG fullkey
            INDEX ON LEFT(detail, 239) TAG nullkey
            Check.Equal(240, (INT)DbOrderInfo(DBOI_KEYSIZE, NIL, "fullkey"))
            Check.Equal(240, (INT)DbOrderInfo(DBOI_KEYSIZE, NIL, "nullkey"))
        }, FALSE)

    [Theory, InlineData("note", 34), InlineData("LEFT(note, 0)", 112), ;
        InlineData("LEFT(note, 241)", 112), InlineData("LEFT(detail, 240)", 112), ;
        InlineData("IIF(id == 17, LEFT(note, 10), LEFT(note, 4))", 2199)];
    METHOD RejectedMemoKeyKeepsTag(expression AS STRING, errorCode AS INT) AS VOID
        RunInEmbeddedSqlScope({ =>
            CREATE TABLE edits FREE (id I, note M, detail M NULL)
            INSERT INTO edits VALUES (17, "saved", "value")
            INDEX ON id TAG byid
            VAR failure := Check.ThrowsAny<Error>((Action){ => DbCreateOrder("byid",, expression) })
            Check.Equal((DWORD)errorCode, failure:SubCode)
            Check.Equal(1, (INT)OrdCount())
            Check.True(Seek(17, "edits", "byid"))
            USE
            USE edits EXCLUSIVE
            Check.True(Seek(17, "edits", "byid"))
            Check.Equal("saved", (STRING)FieldGet(2))
        }, FALSE)

    // At EOF id is zero, so a four-byte tag can overflow on a real row.
    PRIVATE STATIC METHOD CreateVariableKey(candidateKey := FALSE AS LOGIC) AS VOID
        IF candidateKey
            INDEX ON IIF(id == 1, LEFT(note, 10), LEFT(note, 4)) TAG bymemo CANDIDATE
        ELSE
            INDEX ON IIF(id == 1, LEFT(note, 10), LEFT(note, 4)) TAG bymemo
        ENDIF

    [Fact];
    METHOD MemoOverflowBuild() AS VOID
        RunInEmbeddedSqlScope({ =>
            CREATE TABLE edits FREE (id I, note M)
            INSERT INTO edits VALUES (2, "good")
            INSERT INTO edits VALUES (1, "toolong")
            Check.Equal(2199u, Check.ThrowsAny<Error>((Action){ => CreateVariableKey() }):SubCode)
            Check.Equal(0, (INT)OrdCount())
            INDEX ON IIF(id == 1, LEFT(note, 10), LEFT(note, 4)) TAG bymemo FOR id != 1
            INSERT INTO edits VALUES (1, "excluded")
            Check.True(DbSeek("good"))
            Check.False(DbSeek("tool"))
            Check.False(DbSeek("excl"))
        }, FALSE)

    [Theory, InlineData(FALSE, FALSE), InlineData(TRUE, FALSE), InlineData(FALSE, TRUE)];
    METHOD MemoOverflowInsert(candidateKey AS LOGIC, inTransaction AS LOGIC) AS VOID
        RunInEmbeddedSqlScope({ =>
            CREATE TABLE edits FREE (id I, note M)
            INSERT INTO edits VALUES (2, "same")
            CreateVariableKey(candidateKey)
            IF inTransaction
                Check.True(MakeTransactable())
                BEGIN TRANSACTION
            ENDIF
            // Report the overflow before treating the truncated key as a duplicate.
            Check.Equal(2199u, Check.ThrowsAny<Error>((Action){ =>
                INSERT INTO edits VALUES (1, "same-long")
            }):SubCode)
            Check.Equal(1, (INT)RecCount())
            Check.True(DbSeek("same"))
            Check.Equal(2, (INT)FieldGet(1))
            INSERT INTO edits VALUES (1, "next")
            IF inTransaction
                Check.Equal(1, TxnLevel())
                END TRANSACTION
            ENDIF
            USE
            USE edits EXCLUSIVE
            Check.True(Seek("next", "edits", "bymemo"))
            Check.Equal(2, (INT)RecCount())
        }, FALSE)

    [Theory, InlineData(1), InlineData(3), InlineData(5)];
    METHOD MemoOverflowReplace(mode AS INT) AS VOID
        RunInEmbeddedSqlScope({ =>
            SET MULTILOCKS ON
            CREATE TABLE edits FREE (id I, note M)
            INSERT INTO edits VALUES (1, "good")
            CreateVariableKey()
            Check.True(CursorSetProp("Buffering", mode))
            GO 1
            IF mode == 1
                Check.Equal(2199u, Check.ThrowsAny<Error>((Action){ =>
                    REPLACE note WITH "toolong"
                    IF !DbCommit()
                        THROW RuntimeState.LastRddError
                    ENDIF
                }):SubCode)
            ELSE
                REPLACE note WITH "toolong"
                Check.False(TableUpdate(1))
                LOCAL ARRAY errors[1]
                Check.Equal(1, (INT)AError(errors))
                Check.Equal(2199, (INT)errors[1])
                Check.Equal(1, TableRevert(TRUE))
            ENDIF
            Check.True(DbSeek("good"))
            Check.Equal("good", (STRING)FieldGet(2))
            Check.False(DbSeek("tool"))
        }, FALSE)
END CLASS

END NAMESPACE

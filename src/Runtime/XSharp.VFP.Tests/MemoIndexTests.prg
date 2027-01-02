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
        InlineData("LEFT(note, 241)", 112), InlineData("LEFT(detail, 240)", 112)];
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
END CLASS

END NAMESPACE

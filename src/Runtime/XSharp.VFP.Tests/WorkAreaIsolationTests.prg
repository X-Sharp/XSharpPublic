//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING System.IO
USING System.Text
USING System.Threading
USING XSharp.Data
USING XSharp.Data.Query
USING XSharp.Parsers
USING XSharp.RDD
USING XSharp.RDD.Enums
USING XSharp.RDD.Support
USING XSharp.VFP
USING Xunit

#include "FoxProSql.xh"

FUNCTION TestVfpRuntimeIsolationFixes() AS VOID
    // 1. IndexSeek targeting non-current uArea (both lMovePointer = .F. and .T.,
    //    preserving record pointer including BOF/EOF, order, and caller workarea).
    CREATE CURSOR seek_other (Id I, Name C(10))
    INSERT INTO seek_other VALUES (10, "Ten")
    INSERT INTO seek_other VALUES (20, "Twenty")
    INSERT INTO seek_other VALUES (30, "Thirty")
    DbSelectArea("seek_other")
    Xunit.Assert.True(DbCreateOrder("id_tag",, "Id"))
    Xunit.Assert.True(DbCreateOrder("name_tag",, "Name"))
    OrdSetFocus("id_tag")
    DbGoTo(1)

    CREATE CURSOR seek_curr (Id I)
    INSERT INTO seek_curr VALUES (999)
    DbSelectArea("seek_curr")
    VAR callerArea := Select()

    // Hit with lMovePointer = .F.: must search seek_other (NOT seek_curr), restore order & recno & area.
    Xunit.Assert.True(IndexSeek("Twenty    ", FALSE, "seek_other", "name_tag"))
    Xunit.Assert.Equal(callerArea, Select())
    Xunit.Assert.Equal(1u, ("seek_other")->RecNo())
    Xunit.Assert.Equal("ID_TAG", ("seek_other")->OrdName():ToUpperInvariant())

    // Miss with lMovePointer = .F. from EOF: must stay at EOF on seek_other.
    DbSelectArea("seek_other")
    DbGoBottom()
    DbSkip(1)
    Xunit.Assert.True(Eof())
    DbSelectArea("seek_curr")
    Xunit.Assert.False(IndexSeek("Missing   ", FALSE, "seek_other", "name_tag"))
    Xunit.Assert.Equal(callerArea, Select())
    Xunit.Assert.True(("seek_other")->Eof())
    Xunit.Assert.Equal("ID_TAG", ("seek_other")->OrdName():ToUpperInvariant())

    // Hit with lMovePointer = .T.: moves seek_other to row 2, restores order & caller workarea.
    Xunit.Assert.True(IndexSeek("Twenty    ", TRUE, "seek_other", "name_tag"))
    Xunit.Assert.Equal(callerArea, Select())
    Xunit.Assert.Equal(2u, ("seek_other")->RecNo())
    Xunit.Assert.Equal("ID_TAG", ("seek_other")->OrdName():ToUpperInvariant())

    // Seek() and KeyMatch() targeting non-current area also restore order & caller area.
    Xunit.Assert.True(Seek(30, "seek_other", "id_tag"))
    Xunit.Assert.Equal(callerArea, Select())
    Xunit.Assert.Equal(3u, ("seek_other")->RecNo())
    Xunit.Assert.True(KeyMatch("Ten       ", 2, "seek_other"))
    Xunit.Assert.Equal(callerArea, Select())
    Xunit.Assert.Equal(3u, ("seek_other")->RecNo())
    Xunit.Assert.Equal("ID_TAG", ("seek_other")->OrdName():ToUpperInvariant())

    USE IN seek_curr
    USE IN seek_other

    // 2. Lock() with 0 args, 1 arg (alias / area), and 2 args (record list + alias / NIL).
    PRIVATE pcLockPath := Path.Combine(SetDefault(), "lock_tbl.dbf")
    CREATE TABLE (pcLockPath) FREE (Id I)
    INSERT INTO lock_tbl VALUES (1)
    INSERT INTO lock_tbl VALUES (2)
    INSERT INTO lock_tbl VALUES (3)
    USE IN lock_tbl
    Xunit.Assert.True(DbUseArea(TRUE, "DBFVFP", pcLockPath, "lock_tbl", TRUE, FALSE))
    DbGoTo(1)
    Xunit.Assert.True(Lock())
    Xunit.Assert.True(IsRLocked(1))
    DbUnlock()

    CREATE CURSOR lock_other (Id I)
    INSERT INTO lock_other VALUES (10)
    DbSelectArea("lock_other")
    Xunit.Assert.True(Lock("lock_tbl"))
    Xunit.Assert.True(IsRLocked(1, "lock_tbl"))
    ("lock_tbl")->DbUnlock()

    Xunit.Assert.True(Lock("1,3", "lock_tbl"))
    Xunit.Assert.True(IsRLocked(1, "lock_tbl"))
    Xunit.Assert.False(IsRLocked(2, "lock_tbl"))
    Xunit.Assert.True(IsRLocked(3, "lock_tbl"))
    ("lock_tbl")->DbUnlock()

    DbSelectArea("lock_tbl")
    Xunit.Assert.True(Lock("2,3", NIL))
    Xunit.Assert.True(IsRLocked(2))
    Xunit.Assert.True(IsRLocked(3))
    DbUnlock()
    USE IN lock_other
    USE IN lock_tbl

    // 3. Multi-pattern FIELDS EXCEPT in COPY TO (__DbFieldWild) excludes ALL patterns without duplicates.
    CREATE CURSOR exc_src (Alpha I, Apex I, Beta I, Bravo I, Gamma I, Delta I)
    INSERT INTO exc_src VALUES (1, 2, 3, 4, 5, 6)
    DbSelectArea("exc_src")
    VAR filteredFields := __DbFieldWild("", "a*, b*", TRUE)
    Xunit.Assert.Equal(2u, ALen(filteredFields))
    Xunit.Assert.Equal("GAMMA", (STRING)filteredFields[1])
    Xunit.Assert.Equal("DELTA", (STRING)filteredFields[2])

    VAR copyOutPath := Path.Combine(SetDefault(), "exc_copy.dbf")
    Xunit.Assert.True(DbCopyFox(copyOutPath, "dbf", filteredFields, NIL, NIL, NIL, NIL, FALSE, NIL, NIL, NIL, FALSE, FALSE))
    Xunit.Assert.True(DbUseArea(TRUE, "DBFVFP", copyOutPath, "exc_copy", FALSE, FALSE))
    Xunit.Assert.Equal(2u, FCount())
    Xunit.Assert.Equal("GAMMA", FieldName(1), StringComparer.OrdinalIgnoreCase)
    Xunit.Assert.Equal("DELTA", FieldName(2), StringComparer.OrdinalIgnoreCase)
    USE IN exc_copy
    USE IN exc_src
    RETURN


//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING XUnit

BEGIN NAMESPACE XSharp.VFP.Tests
    // SCAN, LOCATE and CONTINUE with a scope
    CLASS ScanScopeTests

        STATIC CONSTRUCTOR
            XSharp.RuntimeState.Dialect := XSharpDialect.FoxPro
            RegisterFoxMemVarSupport()
        END CONSTRUCTOR

        [Fact, Trait("Category", "ScanScope")];
        METHOD ScanWhileStartsAtTheCurrentRecord AS VOID
            LOCAL cIds AS STRING
            TRY
                SELF:CreateTestCursor()
                GO TOP
                cIds := ""
                SCAN WHILE curscan->id < 3
                    cIds += AsString(curscan->id)
                ENDSCAN
                Assert.Equal("12", cIds)
                Assert.Equal(3, (INT) RecNo())
                Assert.False(Eof())

                GO 2
                cIds := ""
                SCAN REST WHILE curscan->id < 4
                    cIds += AsString(curscan->id)
                ENDSCAN
                Assert.Equal("23", cIds)
                Assert.Equal(4, (INT) RecNo())
                Assert.False(Eof())

                GO TOP
                cIds := ""
                SCAN FOR curscan->id % 2 = 1 WHILE curscan->id < 4
                    cIds += AsString(curscan->id)
                ENDSCAN
                Assert.Equal("13", cIds)
                Assert.Equal(4, (INT) RecNo())
                Assert.False(Eof())

                GO 3
                cIds := ""
                SCAN WHILE curscan->id < 3
                    cIds += AsString(curscan->id)
                ENDSCAN
                Assert.Equal("", cIds)
                Assert.Equal(3, (INT) RecNo())
                Assert.False(Eof())

                GO 4
                cIds := ""
                SCAN WHILE curscan->id > 0
                    cIds += AsString(curscan->id)
                ENDSCAN
                Assert.Equal("45", cIds)
                Assert.Equal(6, (INT) RecNo())
                Assert.True(Eof())
            FINALLY
                USE IN curscan
            END TRY
        END METHOD

        [Fact, Trait("Category", "ScanScope")];
        METHOD ScanRestStartsAtTheCurrentRecord AS VOID
            LOCAL cIds AS STRING
            TRY
                SELF:CreateTestCursor()
                GO 3
                cIds := ""
                SCAN REST
                    cIds += AsString(curscan->id)
                ENDSCAN
                Assert.Equal("345", cIds)
                Assert.Equal(6, (INT) RecNo())
                Assert.True(Eof())

                SKIP 0
                cIds := ""
                SCAN REST
                    cIds += AsString(curscan->id)
                ENDSCAN
                Assert.Equal("", cIds)
                Assert.Equal(6, (INT) RecNo())
                Assert.True(Eof())
            FINALLY
                USE IN curscan
            END TRY
        END METHOD

        [Fact, Trait("Category", "ScanScope")];
        METHOD ScanNextCountsTheVisitedRecords AS VOID
            LOCAL cIds AS STRING
            TRY
                SELF:CreateTestCursor()
                GO 3
                cIds := ""
                SCAN NEXT 2
                    cIds += AsString(curscan->id)
                ENDSCAN
                Assert.Equal("34", cIds)
                Assert.Equal(4, (INT) RecNo())
                Assert.False(Eof())

                GO TOP
                cIds := ""
                SCAN NEXT 4 FOR curscan->id % 2 = 0
                    cIds += AsString(curscan->id)
                ENDSCAN
                Assert.Equal("24", cIds)
                Assert.Equal(4, (INT) RecNo())
                Assert.False(Eof())

                GO 2
                cIds := ""
                SCAN NEXT 3 WHILE curscan->id < 3
                    cIds += AsString(curscan->id)
                ENDSCAN
                Assert.Equal("2", cIds)
                Assert.Equal(3, (INT) RecNo())
                Assert.False(Eof())

                GO 4
                cIds := ""
                SCAN NEXT 5
                    cIds += AsString(curscan->id)
                ENDSCAN
                Assert.Equal("45", cIds)
                Assert.Equal(6, (INT) RecNo())
                Assert.True(Eof())
            FINALLY
                USE IN curscan
            END TRY
        END METHOD

        [Fact, Trait("Category", "ScanScope")];
        METHOD ScanRecordVisitsOneRecord AS VOID
            LOCAL cIds AS STRING
            TRY
                SELF:CreateTestCursor()
                GO TOP
                cIds := ""
                SCAN RECORD 3
                    cIds += AsString(curscan->id)
                ENDSCAN
                Assert.Equal("3", cIds)
                Assert.Equal(3, (INT) RecNo())
                Assert.False(Eof())
            FINALLY
                USE IN curscan
            END TRY
        END METHOD

        [Fact, Trait("Category", "ScanScope")];
        METHOD ScanVisitsTheCurrentRecordWhenItIsDeleted AS VOID
            LOCAL cIds AS STRING
            VAR lOld := RuntimeState.Deleted
            TRY
                SELF:CreateTestCursor()
                DELETE FOR curscan->id = 2
                SetDeleted(TRUE)
                GO 2
                cIds := ""
                SCAN REST
                    cIds += AsString(curscan->id)
                ENDSCAN
                Assert.Equal("2345", cIds)
                Assert.Equal(6, (INT) RecNo())
                Assert.True(Eof())

                GO 2
                cIds := ""
                SCAN WHILE curscan->id < 4
                    cIds += AsString(curscan->id)
                ENDSCAN
                Assert.Equal("23", cIds)
                Assert.Equal(4, (INT) RecNo())
                Assert.False(Eof())

                GO TOP
                cIds := ""
                SCAN NEXT 3
                    cIds += AsString(curscan->id)
                ENDSCAN
                Assert.Equal("134", cIds)
                Assert.Equal(4, (INT) RecNo())
                Assert.False(Eof())
            FINALLY
                SetDeleted(lOld)
                USE IN curscan
            END TRY
        END METHOD

        [Fact, Trait("Category", "ScanScope")];
        METHOD LocateStartsAtTheCurrentRecord AS VOID
            TRY
                SELF:CreateTestCursor()
                GO 2
                LOCATE REST FOR curscan->id >= 2
                SELF:CheckFound(TRUE, 2)
                GO 2
                LOCATE FOR curscan->id >= 2 WHILE curscan->id < 4
                SELF:CheckFound(TRUE, 2)
                GO 2
                LOCATE NEXT 2 FOR curscan->id >= 2
                SELF:CheckFound(TRUE, 2)
                GO 2
                LOCATE NEXT 2 FOR curscan->id >= 4
                SELF:CheckFound(FALSE, 3)
                GO 2
                LOCATE WHILE curscan->id < 2
                SELF:CheckFound(FALSE, 2)
            FINALLY
                USE IN curscan
            END TRY
        END METHOD

        [Fact, Trait("Category", "ScanScope")];
        METHOD ContinueKeepsTheNextCount AS VOID
            TRY
                SELF:CreateTestCursor()
                GO TOP
                LOCATE NEXT 3 FOR curscan->id > 0
                SELF:CheckFound(TRUE, 1)
                CONTINUE
                SELF:CheckFound(TRUE, 2)
                CONTINUE
                SELF:CheckFound(TRUE, 3)
                CONTINUE
                SELF:CheckFound(FALSE, 3)
                CONTINUE
                SELF:CheckFound(FALSE, 3)
            FINALLY
                USE IN curscan
            END TRY
        END METHOD

        [Fact, Trait("Category", "ScanScope")];
        METHOD ContinueStaysOnTheRecordThatFailsTheWhile AS VOID
            TRY
                SELF:CreateTestCursor()
                GO TOP
                LOCATE FOR curscan->id > 0 WHILE curscan->id < 3
                SELF:CheckFound(TRUE, 1)
                CONTINUE
                SELF:CheckFound(TRUE, 2)
                CONTINUE
                SELF:CheckFound(FALSE, 3)
            FINALLY
                USE IN curscan
            END TRY
        END METHOD

        [Fact, Trait("Category", "ScanScope")];
        METHOD ContinueWorksAfterLocateWithoutFor AS VOID
            TRY
                SELF:CreateTestCursor()
                LOCATE
                SELF:CheckFound(TRUE, 1)
                CONTINUE
                SELF:CheckFound(TRUE, 2)
            FINALLY
                USE IN curscan
            END TRY
        END METHOD

        PRIVATE METHOD CheckFound(lFound AS LOGIC, nRec AS INT) AS VOID
            Assert.Equal(lFound, Found())
            Assert.Equal(nRec, (INT) RecNo())
        END METHOD

        PRIVATE METHOD CreateTestCursor() AS VOID
            CREATE CURSOR curscan (id I)
            FOR VAR i := 1 TO 5
                APPEND BLANK
                REPLACE id WITH i
            NEXT
            GO TOP
        END METHOD
    END CLASS
END NAMESPACE

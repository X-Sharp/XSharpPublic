//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING XUnit

BEGIN NAMESPACE XSharp.VFP.Tests
    // LOOP and EXIT inside SCAN. nCount stops a loop that doesn't move to the next record.
    CLASS ScanLoopTests

        STATIC CONSTRUCTOR
            XSharp.RuntimeState.Dialect := XSharpDialect.FoxPro
            RegisterFoxMemVarSupport()
        END CONSTRUCTOR

        [Fact, Trait("Category", "ScanLoop")];
        METHOD LoopMovesToTheNextRecord AS VOID
            LOCAL cIds := "" AS STRING
            LOCAL nCount := 0 AS INT
            TRY
                SELF:CreateTestCursor("curloop")
                SCAN FOR curloop->id < 5
                    nCount += 1
                    IF nCount > 20
                        EXIT
                    ENDIF
                    IF curloop->id = 2
                        LOOP
                    ENDIF
                    cIds += AsString(curloop->id)
                ENDSCAN
                Assert.Equal("134", cIds)
                Assert.Equal(4, nCount)
                Assert.True(Eof())
            FINALLY
                USE IN curloop
            END TRY
        END METHOD

        [Fact, Trait("Category", "ScanLoop")];
        METHOD LoopOnTheLastRecordEndsTheScan AS VOID
            LOCAL nCount := 0 AS INT
            TRY
                SELF:CreateTestCursor("curloop")
                SCAN
                    nCount += 1
                    IF nCount <= 20
                        LOOP
                    ENDIF
                    EXIT
                END SCAN
                Assert.Equal(5, nCount)
                Assert.True(Eof())
            FINALLY
                USE IN curloop
            END TRY
        END METHOD

        [Fact, Trait("Category", "ScanLoop")];
        METHOD LoopAndExitInDoCase AS VOID
            LOCAL cIds := "" AS STRING
            LOCAL nCount := 0 AS INT
            TRY
                SELF:CreateTestCursor("curloop")
                SCAN
                    nCount += 1
                    DO CASE
                    CASE nCount > 20
                        EXIT
                    CASE curloop->id = 2
                        LOOP
                    CASE curloop->id = 4
                        EXIT
                    ENDCASE
                    cIds += AsString(curloop->id)
                ENDSCAN
                Assert.Equal("13", cIds)
                Assert.Equal(4, (INT) RecNo())
            FINALLY
                USE IN curloop
            END TRY
        END METHOD

        [Fact, Trait("Category", "ScanLoop")];
        METHOD LoopInNestedScans AS VOID
            LOCAL cIds := "" AS STRING
            LOCAL nCount := 0 AS INT
            TRY
                SELF:CreateTestCursor("curinner")
                SELF:CreateTestCursor("curloop")
                SCAN FOR curloop->id < 4
                    nCount += 1
                    IF nCount > 20
                        EXIT
                    ENDIF
                    IF curloop->id = 2
                        LOOP
                    ENDIF
                    SELECT curinner
                    SCAN FOR curinner->id <= curloop->id
                        nCount += 1
                        IF nCount > 20
                            EXIT
                        ENDIF
                        IF curinner->id = 2
                            LOOP
                        ENDIF
                        cIds += AsString(curloop->id) + AsString(curinner->id) + ","
                    ENDSCAN
                    SELECT curloop
                ENDSCAN
                Assert.Equal("11,31,33,", cIds)
                Assert.Equal(7, nCount)
            FINALLY
                USE IN curloop
                USE IN curinner
            END TRY
        END METHOD

        [Fact, Trait("Category", "ScanLoop")];
        METHOD ScanWithoutRecordsSkipsTheBody AS VOID
            LOCAL nCount := 0 AS INT
            TRY
                SELF:CreateTestCursor("curloop")
                SCAN FOR curloop->id > 9
                    nCount += 1
                ENDSCAN
                Assert.Equal(0, nCount)
                Assert.True(Eof())
            FINALLY
                USE IN curloop
            END TRY
        END METHOD

        PRIVATE METHOD CreateTestCursor(cAlias AS STRING) AS VOID
            CREATE CURSOR (cAlias) (id I)
            FOR VAR i := 1 TO 5
                APPEND BLANK
                REPLACE id WITH i
            NEXT
            GO TOP
        END METHOD
    END CLASS
END NAMESPACE

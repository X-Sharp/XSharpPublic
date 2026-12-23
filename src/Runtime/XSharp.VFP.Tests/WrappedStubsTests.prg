//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
USING System
USING System.Collections.Generic
USING System.Linq
USING System.Text
USING XUnit

using System.Diagnostics

BEGIN NAMESPACE XSharp.VFP.Tests
    CLASS WrappedStubsTests
        [Fact, Trait("Category", "RuntimeCore")];
        METHOD DiskSpaceTest() AS VOID
            LOCAL nFreeSpace AS REAL8
            LOCAL nTotalSpace AS REAL8

            // 2 = Default FreeSpace
            nFreeSpace := DiskSpace()
            Assert.True(nFreeSpace > 0, "Free space should be greater than 0")

            // 1 = Total size
            nTotalSpace := DiskSpace("", 1)
            Assert.True(nTotalSpace > 0, "Total space should be greater than 0")

            // nTotalSpace should be greater or equal than nFreeSpace
            Assert.True(nTotalSpace >= nFreeSpace, "Total space must be >= Free space")
        END METHOD

        #pragma options ("undeclared", on)
        [Fact, Trait("Category", "RuntimeCore")];
        METHOD ADirTest() AS VOID
            LOCAL ARRAY files(1)
            VAR folder := System.IO.Path.Combine(System.IO.Path.GetTempPath(), Guid.NewGuid():ToString("N"))
            VAR fileName := "AdirTest.tmp"
            VAR path := System.IO.Path.Combine(folder, fileName)
            VAR pattern := System.IO.Path.Combine(folder, "*.*")
            System.IO.Directory.CreateDirectory(folder)
            TRY
                files[1] := "before"
                Assert.Equal(0, (INT)ADir(files, pattern))
                Assert.Equal("before", (STRING)files[1])
                System.IO.File.WriteAllText(path, "x")
                Assert.Equal(1, (INT)ADir(files, pattern))
                Assert.Equal(5, (INT)files:Columns)
                Assert.Equal(1, (INT)files:Rows)
                Assert.Equal(fileName:ToUpperInvariant(), (STRING)files[1, 1])
                Assert.Equal(1, (INT)files[1, 2])

                Assert.Equal(1, (INT)ADir(files, pattern, "", 1))
                Assert.Equal(fileName, (STRING)files[1, 1])
                Assert.Equal(0, (INT)ADir(files, path + ".missing"))
                Assert.Equal(fileName, (STRING)files[1, 1])

                // Exercise implicit array creation with an undeclared name.
                #pragma warnings (9073, off)
                VAR count := (INT)ADir(aNonExistentArray, pattern)
                Assert.Equal(1, count)
                Assert.Equal(5, (INT)aNonExistentArray:Columns)
                Assert.Equal(count, (INT)aNonExistentArray:Rows)
                #pragma warnings (9073, default)
            FINALLY
                System.IO.File.Delete(path)
                System.IO.Directory.Delete(folder)
            END TRY
        END METHOD
        #pragma options("undeclared", default)

        #pragma options ("undeclared", on)
        [Fact];
        METHOD ACopyTest() AS VOID
            DIMENSION aTest[3]
            aTest[1] := "Apple"
            aTest[2] := "Banana"
            aTest[3] := "Pineapple"

            VAR nElements := (INT)ACopy(aTest, aCopied)

            Assert.True(nElements > 0)
            Assert.Equal(3, (INT)ALEN(aCopied))
        END METHOD
        #pragma options ("undeclared", default)

        [Fact, Trait("Category", "RuntimeCore")];
        METHOD VersionTest() AS VOID
            LOCAL uRet AS USUAL

            // (0) default
            uRet := Version()
            Assert.True(IsString(uRet))
            Assert.True(((STRING)uRet):Contains("XSharp"))

            // VERSION(2) -> Numeric
            uRet := Version(2)
            Assert.True(IsNumeric(uRet))
            Assert.Equal(2, (INT)uRet)

            // VERSION(3) -> "00"
            uRet := Version(3)
            Assert.True(IsString(uRet))
            Assert.Equal("00", (STRING)uRet)

            // VERSION(5) -> n * 100
            uRet := Version(5)
            Assert.True(IsNumeric(uRet))
            Assert.True((INT)uRet >= 200) // X# 2.24 -> 200

        END METHOD
    END CLASS
END NAMESPACE // XSharp.Runtime.VFP.Tests

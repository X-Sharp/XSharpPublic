//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

#pragma options ("az", ON)

USING System
USING System.IO
USING Xunit
USING XSharp.RDD
USING XSharp.RDD.Enums
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.RDD.Tests
    [Trait("Suite", "EmbeddedSQL")];
    PUBLIC CLASS FlexDriverTests
        [Theory, InlineData(TYPEOF(DBFFPT), ".FPT", FALSE, DBFVersion.FoxBaseDBase3WithMemo), ;
            InlineData(TYPEOF(DBFMEMO), ".DBV", FALSE, DBFVersion.FoxBaseDBase3NoMemo), ;
            InlineData(TYPEOF(DBFMEMO), ".DBV", TRUE, DBFVersion.VO), ;
            InlineData(TYPEOF(DBFMEMOCDX), ".DBV", TRUE, DBFVersion.FoxBaseDBase3NoMemo), ;
            InlineData(TYPEOF(DBFCDX), ".FPT", FALSE, DBFVersion.FoxPro2WithMemo), ;
            InlineData(TYPEOF(DBFVFP), ".FPT", FALSE, DBFVersion.VisualFoxPro)];
        PUBLIC METHOD MemoFields(driver AS System.Type, extension AS STRING, useAnsi AS LOGIC, version AS DBFVersion) AS VOID
            WithRddDirectory({dir =>
                VAR info := DbOpenInfo{Path.Combine(dir, "notes.dbf"), "notes", 1, FALSE, FALSE}
                VAR oldAnsi := RuntimeState.Ansi
                VAR oldSize := RuntimeState.MemoBlockSize
                VAR oldExt := RuntimeState.SetValue(Set.MemoExt, "")
                TRY
                    RuntimeState.Ansi := useAnsi
                    RuntimeState.MemoBlockSize := 64
                    USING VAR table := (DBF)Activator.CreateInstance(driver)
                    VAR raw := (IRawData)table
                    Assert.False(raw:ReturnRawData)
                    Assert.Equal(driver:Name, table:Driver)
                    Assert.Equal(DB_MEMO_FPT, (INT)table:Info(DbInfo.DBI_MEMOTYPE, NULL))
                    Assert.Equal(DB_MEMOVER_STD, (INT)table:Info(DbInfo.DBI_MEMOVERSION, NULL))
                    VAR width := IIF(driver == TYPEOF(DBFVFP), 4, 10)
                    table:SetFieldExtent(2)
                    table:CreateFields(<RddFieldInfo>{RddFieldInfo{"Code", "C", 3, 0}, RddFieldInfo{"Notes", "M", width, 0}})
                    Assert.True(table:Create(info))
                    Assert.Equal(extension, (STRING)table:Info(DbInfo.DBI_MEMOEXT, NULL))
                    Assert.True((LOGIC)table:Info(DbInfo.DBI_ISDBF, NULL))
                    Assert.True(table:Append(TRUE))
                    Assert.True(table:PutValue(1, "abc"))
                    Assert.True(table:PutValue(2, "Hi"))
                    Assert.True(table:Close())
                    Assert.Equal((BYTE)version, File.ReadAllBytes(info:FullName)[0])
                    Assert.Equal(".FPT", (STRING)table:Info(DbInfo.DBI_MEMOEXT, NULL))

                    Assert.True(table:Open(info))
                    Assert.True(table:GoTop())
                    Assert.Equal(extension, (STRING)table:Info(DbInfo.DBI_MEMOEXT, NULL))
                    Assert.Equal("C", (STRING)table:FieldInfo(1, DbFieldInfo.DBS_TYPE, NULL))
                    Assert.Equal("M", (STRING)table:FieldInfo(2, DbFieldInfo.DBS_TYPE, NULL))
                    Assert.Equal("C", (STRING)table:FieldInfo(2, DbFieldInfo.DBS_BLOB_TYPE, NULL))
                    Assert.Equal(10, (INT)table:FieldInfo(2, DbFieldInfo.DBS_BLOB_LEN, NULL))
                    Assert.Equal(1032, (INT)table:FieldInfo(2, DbFieldInfo.DBS_BLOB_POINTER, NULL))
                    Assert.Equal("Hi", (STRING)table:Info(DbInfo.DBI_MEMOFIELD, 2))
                    raw:ReturnRawData := TRUE
                    Assert.Equal("abc", (STRING)table:GetValue(1))
                    Assert.Equal<BYTE>(<BYTE>{0, 0, 0, 1, 0, 0, 0, 2, 72, 105}, (BYTE[])table:GetValue(2))
                    raw:ReturnRawData := FALSE
                    Assert.Equal("Hi", (STRING)table:GetValue(2))
                    Assert.True(table:Close())
                FINALLY
                    RuntimeState.SetValue(Set.MemoExt, oldExt)
                    RuntimeState.MemoBlockSize := oldSize
                    RuntimeState.Ansi := oldAnsi
                END TRY
            })
            RETURN

        // AbstractMemo reads virtual owner properties before the driver can assign its memo.
        PRIVATE CLASS DerivedFpt INHERIT DBFFPT
            OVERRIDE PROPERTY ReadOnly AS LOGIC GET (LOGIC)SELF:Info(DbInfo.DBI_ISREADONLY, NULL)
        END CLASS

        PRIVATE CLASS DerivedDbv INHERIT DBFMEMO
            OVERRIDE PROPERTY ReadOnly AS LOGIC GET (LOGIC)SELF:Info(DbInfo.DBI_ISREADONLY, NULL)
        END CLASS

        PRIVATE CLASS DerivedCdx INHERIT DBFMEMOCDX
            OVERRIDE PROPERTY ReadOnly AS LOGIC
                GET
                    Assert.Equal(".FPT", SELF:Info(DbInfo.DBI_MEMOEXT, NULL))
                    RETURN (LOGIC)SELF:Info(DbInfo.DBI_ISREADONLY, NULL)
                END GET
            END PROPERTY
        END CLASS

        [Fact];
        PUBLIC METHOD InfoDuringConstruction() AS VOID
            USING VAR fpt := DerivedFpt{}
            USING VAR dbv := DerivedDbv{}
            USING VAR cdx := DerivedCdx{}
            Assert.False(fpt:ReadOnly)
            Assert.False(dbv:ReadOnly)
            Assert.False(cdx:ReadOnly)
            RETURN

        [Fact];
        PUBLIC METHOD ClosedMemoInfo() AS VOID
            USING VAR fpt := DBFFPT{}
            USING VAR dbv := DBFMEMO{}
            USING VAR cdx := DBFMEMOCDX{}
            USING VAR ntx := DBFNTX{}
            // Closed DBV drivers share the FPT extension setting, even through the NTX parent.
            VAR previous := dbv:Info(DbInfo.DBI_MEMOEXT, ".custom")
            TRY
                Assert.Equal(".FPT", previous)
                Assert.Equal(".custom", fpt:Info(DbInfo.DBI_MEMOEXT, NULL))
                Assert.Equal(".custom", cdx:Info(DbInfo.DBI_MEMOEXT, NULL))
                Assert.Equal(".DBT", ntx:Info(DbInfo.DBI_MEMOEXT, NULL))
                Assert.Equal(DB_MEMO_DBT, (INT)ntx:Info(DbInfo.DBI_MEMOTYPE, NULL))
                dbv:Info(DbInfo.DBI_MEMOBLOCKSIZE, 128)
                Assert.Equal((WORD)128, (WORD)dbv:Info(DbInfo.DBI_MEMOBLOCKSIZE, 64))
                Assert.Equal((WORD)64, (WORD)dbv:Info(DbInfo.DBI_MEMOBLOCKSIZE, NULL))
            FINALLY
                dbv:Info(DbInfo.DBI_MEMOEXT, previous)
            END TRY
            RETURN
    END CLASS
END NAMESPACE

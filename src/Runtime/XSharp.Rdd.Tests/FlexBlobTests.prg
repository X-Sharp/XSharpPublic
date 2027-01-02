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
    PUBLIC CLASS FlexBlobTests
        PRIVATE STATIC METHOD WithBlobs(driver AS System.Type, work AS Action<Workarea, STRING>, kind := "M" AS STRING) AS VOID
            WithRddDirectory({dir =>
                USING VAR table := (Workarea)Activator.CreateInstance(driver)
                VAR name := Path.Combine(dir, IIF(table IS DBFBLOB, "data.dbv", "data.dbf"))
                IF table IS DBF
                    table:SetFieldExtent(1)
                    table:CreateFields(<RddFieldInfo>{RddFieldInfo{"Payload", kind, IIF(table IS DBFVFP, 4, 10), 0}})
                ENDIF
                Assert.True(table:Create(DbOpenInfo{name, "data", 1, FALSE, FALSE}))
                TRY
                    work(table, dir)
                FINALLY
                    table:Close()
                END TRY
            })
            RETURN

        PRIVATE STATIC METHOD CheckValue(table AS DBFFPT, value AS OBJECT, block AS BYTE[]) AS VOID
            Assert.True(table:Append(TRUE))
            Assert.True(table:PutValue(1, value))
            Assert.True(table:GoCold())
            table:ReturnRawData := TRUE
            Assert.Equal<BYTE>(block, (BYTE[])table:GetValue(1))
            table:ReturnRawData := FALSE
            Assert.Equal(value, table:GetValue(1))
            RETURN

        [Fact];
        PUBLIC METHOD MemoTokens() AS VOID
            WithBlobs(TYPEOF(DBFFPT), {area, dir =>
                VAR table := (DBFFPT)area
                CheckValue(table, TRUE, <BYTE>{0, 0, 3, 0xEF, 0, 0, 0, 0})
                CheckValue(table, FALSE, <BYTE>{0, 0, 3, 0xF0, 0, 0, 0, 0})
                CheckValue(table, -2, <BYTE>{0, 0, 3, 0xF6, 0, 0, 0, 4, 255, 255, 255, 254})
                CheckValue(table, <BYTE>{0, 255, 0}, <BYTE>{0, 0, 0, 0, 0, 0, 0, 3, 0, 255, 0})
                CheckValue(table, "ABCD", <BYTE>{0, 0, 0, 1, 0, 0, 0, 4, 65, 66, 67, 68})
                VAR request := BlobData{}{Data := 1, Start := 2, Length := 2}
                Assert.Equal("BC", table:Info(DbInfo.BLOB_GET, request))
                request:Start := 4
                Assert.Equal("D", table:Info(DbInfo.BLOB_GET, request))
            })
            RETURN

        [Fact];
        PUBLIC METHOD StoredArrays() AS VOID
            WithBlobs(TYPEOF(DBFVFP), {table, dir =>
                Assert.True(table:Append(TRUE))
                // Array32 with a nested Array16. Only the outer token is big-endian.
                VAR block := <BYTE>{0, 0, 3, 0xEC, 0, 0, 0, 23, 5, 0, 0, 0, ;
                    0, 5, 0x78, 0x56, 0x34, 0x12, 7, 2, 0, 65, 66, 12, 2, 0, 25, 26, 3, 254, 255}
                Assert.True(table:PutValue(1, block))
                VAR items := (OBJECT[])table:GetValue(1)
                Assert.Equal(5, items:Length)
                Assert.Same(DBNull.Value, items[0])
                Assert.Equal(0x12345678, items[1])
                Assert.Equal("AB", items[2])
                Assert.Equal<OBJECT>(<OBJECT>{TRUE, FALSE}, (OBJECT[])items[3])
                Assert.Equal((SHORT)-2, items[4])
                // Unsupported code block element.
                Assert.True(table:PutValue(1, <BYTE>{0, 0, 3, 0xEA, 0, 0, 0, 3, 1, 0, 13}))
                VAR failure := Assert.Throws<RddError>({ => table:GetValue(1) })
                Assert.Equal((DWORD)Gencode.EG_DATATYPE, failure:GenCode)
            }, "G:B")
            RETURN

        [Theory, InlineData(TYPEOF(DBFBLOB)), InlineData(TYPEOF(DBFFPT)), InlineData(TYPEOF(DBFMEMO))];
        PUBLIC METHOD DirectReads(driver AS System.Type) AS VOID
            WithBlobs(driver, {table, dir =>
                VAR request := BlobData{}{Data := "abcde", Length := Int32.MaxValue}
                Assert.Null(table:Info(DbInfo.BLOB_DIRECT_GET, request))
                request:Pointer := (INT)table:Info(DbInfo.BLOB_DIRECT_PUT, request)
                Assert.True(request:Pointer > 0)
                Assert.Equal("C", table:Info(DbFieldInfo.DBS_BLOB_DIRECT_TYPE, request))
                Assert.Equal(13, table:Info(DbFieldInfo.DBS_BLOB_DIRECT_LEN, request))
                request:Start := -2
                Assert.Equal("de", table:Info(DbInfo.BLOB_DIRECT_GET, request))
                request:Data := <BYTE>{0, 255, 128, 1, 0}
                request:Pointer := (INT)table:Info(DbInfo.BLOB_DIRECT_PUT, request)
                Assert.Equal("O", table:Info(DbFieldInfo.DBS_BLOB_DIRECT_TYPE, request))
                Assert.Equal<BYTE>(<BYTE>{1, 0}, (BYTE[])table:Info(DbInfo.BLOB_DIRECT_GET, request))
                request:Start := 2
                request:Length := 2
                Assert.Equal<BYTE>(<BYTE>{255, 128}, (BYTE[])table:Info(DbInfo.BLOB_DIRECT_GET, request))
                request:Data := Object{}
                VAR failure := Assert.Throws<RddError>({ => table:Info(DbInfo.BLOB_DIRECT_PUT, request) })
                Assert.Equal((DWORD)Gencode.EG_ARG, failure:GenCode)
                Assert.Equal<BYTE>(<BYTE>{255, 128}, (BYTE[])table:Info(DbInfo.BLOB_DIRECT_GET, request))
            })
            RETURN

        [Theory, InlineData(TYPEOF(DBFBLOB)), InlineData(TYPEOF(DBFFPT)), ;
            InlineData(TYPEOF(DBFMEMO)), InlineData(TYPEOF(DBFMEMOCDX))];
        PUBLIC METHOD RootDispatch(driver AS System.Type) AS VOID
            WithBlobs(driver, {table, dir =>
                VAR request := BlobData{}{Data := FALSE}
                Assert.Null(table:Info(DbInfo.BLOB_ROOT_GET, request))
                Assert.Null(table:Info(DbInfo.BLOB_DIRECT_GET, "invalid"))
                Assert.True((LOGIC)table:Info(DbInfo.BLOB_ROOT_LOCK, request))
                TRY
                    Assert.True((LOGIC)table:Info(DbInfo.BLOB_ROOT_PUT, request))
                    Assert.False((LOGIC)table:Info(DbInfo.BLOB_ROOT_GET, request))
                    request:Data := Object{}
                    VAR failure := Assert.Throws<RddError>({ => table:Info(DbInfo.BLOB_ROOT_PUT, request) })
                    Assert.Equal((DWORD)Gencode.EG_ARG, failure:GenCode)
                    Assert.False((LOGIC)table:Info(DbInfo.BLOB_ROOT_GET, request))
                    request:Data := "replacement"
                    Assert.True((LOGIC)table:Info(DbInfo.BLOB_ROOT_PUT, request))
                    Assert.Equal(request:Data, table:Info(DbInfo.BLOB_ROOT_GET, request))
                FINALLY
                    Assert.True((LOGIC)table:Info(DbInfo.BLOB_ROOT_UNLOCK, request))
                END TRY
            })
            RETURN

        [Theory, InlineData(65535, 1), InlineData(65536, 1019)];
        PUBLIC METHOD ImportAndExport(length AS INT, kind AS INT) AS VOID
            WithBlobs(TYPEOF(DBFFPT), {area, dir =>
                VAR table := (DBFFPT)area
                VAR source := Path.Combine(dir, "source.bin")
                VAR target := Path.Combine(dir, "target.bin")
                VAR request := BlobData{}{Data := source}
                Assert.Equal(-1, table:Info(DbInfo.BLOB_DIRECT_IMPORT, request))
                VAR bytes := BYTE[]{length}
                Random{42}:NextBytes(bytes)
                bytes[length - 1] := 0
                File.WriteAllBytes(source, bytes)
                Assert.True(table:Append(TRUE))
                Assert.True(table:PutValueFile(1, source))
                table:ReturnRawData := TRUE
                VAR raw := (BYTE[])table:GetValue(1)
                Assert.Equal(kind, System.Net.IPAddress.NetworkToHostOrder(BitConverter.ToInt32(raw, 0)))
                Assert.Equal(length, System.Net.IPAddress.NetworkToHostOrder(BitConverter.ToInt32(raw, 4)))
                request:Pointer := (INT)table:Info(DbInfo.BLOB_DIRECT_IMPORT, request)
                Assert.True(request:Pointer > 0)
                request:Data := target
                File.WriteAllBytes(target, <BYTE>{42})
                Assert.True((LOGIC)table:Info(DbInfo.BLOB_DIRECT_EXPORT, request))
                Assert.Equal((INT64)length + 1, FileInfo{target}:Length)
                table:Info(DbInfo.BLOB_NMODE, BLOB_EXPORT_OVERWRITE)
                Assert.True((LOGIC)table:Info(DbInfo.BLOB_DIRECT_EXPORT, request))
                Assert.Equal<BYTE>(bytes, File.ReadAllBytes(target))
            })
            RETURN
    END CLASS
END NAMESPACE

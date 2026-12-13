USING System
USING System.IO
USING System.Reflection
USING System.Security.Cryptography
USING XSharp.RDD
USING Xunit
USING XunitAssert := Xunit.Assert

BEGIN NAMESPACE FoxEmbeddedSql.Tests

    // Independent wire templates. Bind only paths, local file IDs, phase,
    // lengths and checksums. Never use the runtime writer for fixture replay.
    PUBLIC CLASS JournalFixtureTests
        PRIVATE STATIC METHOD IdentityOf(name AS STRING) AS UINT64
            USING VAR stream := File.OpenRead(name)
            VAR codec := TYPEOF(DbTransactionManager):Assembly:GetType("XSharp.RDD.DurableUndo", TRUE)
            RETURN (UINT64)codec:GetMethod("Identity", BindingFlags.Static | BindingFlags.NonPublic):Invoke(NULL, <OBJECT>{stream})

        PRIVATE STATIC METHOD WriteName(writer AS BinaryWriter, name AS STRING) AS VOID
            VAR data := System.Text.Encoding.UTF8:GetBytes(name)
            writer:Write(data:Length)
            writer:Write(data)
            RETURN

        PRIVATE STATIC METHOD Finish(buffer AS MemoryStream) AS BYTE[]
            VAR writer := BinaryWriter{buffer}
            buffer:Position := 4
            writer:Write((INT)buffer:Length)
            buffer:Position := buffer:Length
            USING VAR sha := SHA256.Create()
            writer:Write(sha:ComputeHash(buffer:ToArray()))
            RETURN buffer:ToArray()

        PRIVATE STATIC METHOD Frame(log AS BinaryWriter, record AS MemoryStream, previous AS BYTE[]) AS BYTE[]
            USING VAR sha := SHA256.Create()
            VAR data := record:ToArray()
            VAR checksum := sha:ComputeHash(data)
            log:Write(data:Length)
            log:Write(data)
            log:Write(checksum)
            USING VAR pair := MemoryStream{}
            pair:Write(previous, 0, 32)
            pair:Write(checksum, 0, 32)
            RETURN sha:ComputeHash(pair:ToArray())

        [Fact];
        PUBLIC METHOD DdlControlReference() AS VOID
            VAR expected := Convert.FromBase64String("WFNKQ2QAAAABAAAAAQAAAAEAAAAAAAAAAgAAAAABAgMEBQYHCAkKCwwNDg8BAAAAAAAAAAAwAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAJMwblbt5IapixPywq0Ac7Xt98hqs8//GB/DWySjQOc0")
            VAR codec := TYPEOF(DbTransactionManager):Assembly:GetType("XSharp.RDD.JournalFormat", TRUE)
            VAR flags := BindingFlags.Static | BindingFlags.NonPublic
            USING VAR buffer := MemoryStream{}
            VAR token := Guid.Parse("03020100-0504-0706-0809-0a0b0c0d0e0f")
            codec:GetMethod("WriteHeader", flags):Invoke(NULL, <OBJECT>{buffer, 0x434A5358, token, 2})
            VAR writer := BinaryWriter{buffer}
            writer:Write((INT64)1)
            writer:Write((INT64)12288)
            writer:Write(0)
            writer:Write(0)
            writer:Write(BYTE[]{32})
            VAR actual := (BYTE[])codec:GetMethod("Finish", flags):Invoke(NULL, <OBJECT>{buffer})
            XunitAssert.Equal<BYTE>(expected, actual)
            RETURN

        [Theory, InlineData(FALSE, 0), InlineData(FALSE, 1), InlineData(FALSE, 2), InlineData(FALSE, 3), ;
            InlineData(TRUE, 0), InlineData(TRUE, 1), InlineData(TRUE, 2), InlineData(TRUE, 3)];
        PUBLIC METHOD Replay(schema AS LOGIC, phase AS INT) AS VOID
            RunInEmbeddedSqlScope({ =>
                ReplayBound(schema, phase)
            }, FALSE)
            RETURN

        PRIVATE STATIC METHOD ReplayBound(schema AS LOGIC, phase AS INT) AS VOID
            VAR owner := Path.Combine(SetDefault(), "fixture.dbf")
            VAR peer := Path.ChangeExtension(owner, IIF(schema, ".dbc", ".fpt"))
            File.WriteAllText(owner, "data")
            File.WriteAllText(peer, IIF(phase == 1 .OR. phase == 2, "new", "old"))
            USING VAR journal := MemoryStream{}
            journal:Position := 12288
            VAR log := BinaryWriter{journal}
            VAR digest := BYTE[]{32}
            VAR names := IIF(schema, <STRING>{owner, Path.ChangeExtension(owner, ".fpt"), Path.ChangeExtension(owner, ".cdx"), peer}, <STRING>{owner, peer})
            LOCAL count := 0 AS INT
            FOREACH VAR name IN names
                USING VAR record := MemoryStream{}
                VAR writer := BinaryWriter{record}
                IF schema
                    writer:Write(Convert.FromBase64String(IIF(name == peer, "AQEAAAAAAAA=", "AAEAAAAAAAA=")))
                    WriteName(writer, name:Substring(3))
                    VAR identity := IIF(File.Exists(name), IdentityOf(name), (UINT64)0)
                    VAR installed := phase == 2 .AND. name == owner
                    writer:Write(IIF(installed, (UINT64)0, identity))
                    writer:Write(IIF(name == peer, (UINT64)3, IIF(installed, identity, (UINT64)0)))
                ELSE
                    writer:Write(Convert.FromBase64String(IIF(name == owner, "AQAAAAAAAAABAAAAAQAAAA==", "AgAAAAAAAAACAAAAAQAAAA==")))
                    writer:Write(IdentityOf(name))
                    WriteName(writer, name:Substring(3))
                ENDIF
                digest := Frame(log, record, digest)
                count++
            NEXT
            VAR manifest := digest
            IF schema .OR. phase != 0
                USING VAR image := MemoryStream{Convert.FromBase64String(IIF(schema, "AgEAAAAAAABvbGQ=", "AwAAAAAAAAACAAAAAwAAAAAAAAAAAAAAAAAAAG9sZA=="))}
                digest := Frame(log, image, digest)
                count++
                IF schema
                    manifest := digest
                ENDIF
            ENDIF
            USING VAR header := MemoryStream{}
            VAR control := BinaryWriter{header}
            control:Write(Convert.FromBase64String(IIF(schema, "WFNKQwAAAAABAAAAAQAAAAEAAAAAAAAAAgAAAAABAgMEBQYHCAkKCwwNDg8=", "WFNKQwAAAAABAAAAAAAAAAAAAAAAAAAAAQAAAAABAgMEBQYHCAkKCwwNDg8=")))
            control:Write((INT64)7)
            control:Write(journal:Length)
            control:Write(count)
            control:Write(phase)
            control:Write(digest)
            VAR copy := Finish(header)
            FOR VAR slot := 0 TO 2
                journal:Position := slot * 4096
                log:Write(copy)
            NEXT
            File.WriteAllBytes(owner + ".xs-pending", journal:ToArray())
            FOREACH VAR name IN names
                IF name != owner
                    USING VAR buffer := MemoryStream{}
                    VAR writer := BinaryWriter{buffer}
                    writer:Write(Convert.FromBase64String(IIF(schema, "WFNKTAAAAAABAAAAAQAAAAEAAAAAAAAAAgAAAAABAgMEBQYHCAkKCwwNDg8=", "WFNKTAAAAAABAAAAAAAAAAAAAAAAAAAAAQAAAAABAgMEBQYHCAkKCwwNDg8=")))
                    WriteName(writer, owner)
                    WriteName(writer, name)
                    writer:Write(manifest)
                    File.WriteAllBytes(name + ".xs-pending", Finish(buffer))
                ENDIF
            NEXT
            IF phase == 1
                CheckDamagedFrames(owner, peer)
            ENDIF
            DbTransactionManager.RecoverTable(owner)
            XunitAssert.Equal(IIF(phase == 2, "new", "old"), File.ReadAllText(peer))
            XunitAssert.Equal("data", File.ReadAllText(owner))
            XunitAssert.Empty(DbTransactionManager.InspectJournalArtifacts(SetDefault()))
            RETURN

        PRIVATE STATIC METHOD CheckDamagedFrames(owner AS STRING, peer AS STRING) AS VOID
            VAR random := Random{9373}
            VAR extended := Environment.GetEnvironmentVariable("XSHARP_TXN_STRESS") == "1"
            FOREACH VAR name IN <STRING>{owner, peer}
                VAR path := name + ".xs-pending"
                VAR bytes := File.ReadAllBytes(path)
                VAR first := IIF(name == owner, 12288, 0)
                FOR VAR attempt := 1 TO IIF(extended, 64, 2)
                    VAR broken := (BYTE[])bytes:Clone()
                    VAR pos := random:Next(first, bytes:Length) + 1
                    broken[pos] := (BYTE)(255 - broken[pos])
                    File.WriteAllBytes(path, broken)
                    XunitAssert.ThrowsAny<InvalidDataException>({ => DbTransactionManager.RecoverTable(owner) })
                    XunitAssert.Equal<BYTE>(broken, File.ReadAllBytes(path))
                    XunitAssert.Equal("data", File.ReadAllText(owner))
                    XunitAssert.Equal("new", File.ReadAllText(peer))
                NEXT
                File.WriteAllBytes(path, bytes)
            NEXT
            RETURN

        [Fact];
        PUBLIC METHOD PreparationReference() AS VOID
            RunInEmbeddedSqlScope({ =>
                VAR owner := Path.Combine(SetDefault(), "fixture.dbf")
                VAR lease := owner + ".xs-preparing"
                File.WriteAllText(lease, "")
                USING VAR data := MemoryStream{}
                VAR writer := BinaryWriter{data}
                writer:Write(Convert.FromBase64String("WEpTUAAAAAABAAAAAgAAAAABAgMEBQYHCAkKCwwNDg8AAAAA"))
                writer:Write(IdentityOf(lease))
                WriteName(writer, owner)
                File.WriteAllBytes(lease, Finish(data))
                DbTransactionManager.RecoverTable(owner)
                XunitAssert.False(File.Exists(lease))
            }, FALSE)
            RETURN
    END CLASS
END NAMESPACE

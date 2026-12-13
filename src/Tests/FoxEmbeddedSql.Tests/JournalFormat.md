# DBFVFP durable journal 1.0 (provisional)

The format covers local DML publication. Complete recovery with the originating runtime before upgrading any pre-production installation. Upgrade cooperating processes together. DBF, FPT, CDX and database catalog formats are unchanged.

## Compatibility

Keep a reader for every released major version. Write the current version for new publications. Reject unsupported major versions, mandatory features, operations, record kinds and flags before changing data or deleting markers. A later minor version may add optional metadata. Preserve its version, flags, extension bytes and sealed records during recovery. Never downgrade a pending journal. A pre-production signature or GUID-only locator requires the originating runtime.

Numbers are little-endian signed 32-bit integers unless specified. Feature masks are unsigned 32-bit. GUIDs use Guid.ToByteArray order. Strings are strict UTF-8 prefixed by a 32-bit byte count, without a terminator. All digests are 32-byte SHA-256. Checksums detect damage. Directory permissions establish trust.

## Headers

Each header ends in a digest of all preceding header bytes including any extension. The common prefix occupies 44 bytes.

| Byte offset | Meaning |
|---|---|
| 0 | ASCII XSJC for coordinator or XSJL for locator |
| 4 | Header length excluding digest |
| 8, 12 | Major and minor, currently 1 and 0 |
| 16, 20 | Required and optional masks, both initially zero |
| 24 | Operation 1 for DML. Reserve 2 for DDL and 3 for maintenance |
| 28 | 16-byte transaction GUID |

Coordinator control copies start at 0, 4096 and 8192. Each fits in its slot including checksum. Offsets 44 and 52 contain the 64-bit generation and sealed end position. Offsets 60 and 64 contain record count and phase (0 preparing, 1 publishing, 2 committed, 3 restored). The chain digest starts at 68. Optional extension bytes start at 100. Require two identical copies at the highest observed valid generation. Conflicting identities, versions, unsupported headers or a lone newer copy block recovery.

Locators contain the absolute coordinator DBF path, absolute local participant path and chain digest through the last file registration, followed by any optional extension. The header plus digest occupies the whole file. Match version, masks, operation, GUID, paths and manifest before accepting a locator.

## Sealed records

At byte 12288 each frame consists of a 32-bit size, that many bytes of record data (8 bytes to 16 MiB), and a digest over the record data. Starting with 32 zero bytes, hash the concatenation of the previous chain digest and each record digest. Verify both the sealed count and the final chain digest. Ignore unsealed trailing data.

Record data starts with kind and flags. Mandatory records have zero flags. Positive file numbers are unique within the manifest. Register tables first, then auxiliary files, then changes.

| Kind | Remaining fields |
|---|---|
| 1 table | File number, own number, unsigned 64-bit NTFS identity, volume-relative path |
| 2 auxiliary | File number, owning table number, unsigned 64-bit NTFS identity, volume-relative path |
| 3 before-image | File number, 64-bit original length, 64-bit offset, original bytes |
| 4 original length | File number, 64-bit length before extension |

Reserve 256 through 511 for DDL and 512 through 767 for maintenance. Kinds from 32768 with flags exactly 1 are optional metadata. Include them in integrity checks even when skipped. No optional record may affect restoration, file ownership or the commit decision.

Future DDL must bind target, staged and backup names and identities, including absent originals, and discover pending work before opening a possibly missing table. Its recovery handler must cover catalog sidecars and restore the DBF last. Version 1.0 rejects those operations.

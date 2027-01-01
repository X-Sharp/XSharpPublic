# DBFVFP durable journal 1.0 and 1.1 (compatibility baselines)

The format covers local DML and standalone schema publication. Complete recovery with the originating runtime before upgrading any pre-production installation. Upgrade cooperating processes together. DBF, FPT, CDX and database catalog formats are unchanged.

## Compatibility

Keep a reader for every released major version. Write 1.0 for DML and 1.1 for DDL. Keep the reference templates in `JournalFixtureTests` unchanged when adding versions. Certify released files separately on each supported runtime. Reject unsupported major versions, mandatory features, operations, record kinds and flags before changing data or deleting markers. A later minor version may add optional metadata. Preserve its version, flags, extension bytes and sealed records during recovery. Never downgrade a pending journal. A pre-production signature or GUID-only locator requires the originating runtime.

Numbers are little-endian signed 32-bit integers unless specified. Feature masks are unsigned 32-bit. GUIDs use Guid.ToByteArray order. Strings are strict UTF-8 prefixed by a 32-bit byte count, without a terminator. All digests are 32-byte SHA-256. Checksums detect damage. Directory permissions establish trust.

## Headers

Each header ends in a digest of all preceding header bytes including any extension. The common prefix occupies 44 bytes.

| Byte offset | Meaning |
|---|---|
| 0 | ASCII XSJC for coordinator or XSJL for locator |
| 4 | Header length excluding digest |
| 8, 12 | Major and minor, 1.0 for DML and 1.1 for DDL |
| 16, 20 | Required and optional masks, required bit 0 for DDL only, optional mask zero |
| 24 | Operation 1 for DML, 2 for DDL, 3 reserved for maintenance |
| 28 | 16-byte transaction GUID |

Coordinator control copies start at 0, 4096 and 8192. Each fits in its slot including checksum. Offsets 44 and 52 contain the 64-bit generation and sealed end position. Offsets 60 and 64 contain record count and phase (0 preparing, 1 publishing, 2 committed, 3 restored). The chain digest starts at 68. Optional extension bytes start at 100. Require two identical copies at the highest observed valid generation. Conflicting identities, versions, unsupported headers or a lone newer copy block recovery.

Locators contain the absolute coordinator DBF path, absolute local participant path and chain digest through the last file registration for DML or the entire sealed manifest for DDL, followed by any optional extension. The header plus digest occupies the whole file. Match version, masks, operation, GUID, paths and manifest before accepting a locator.

## Sealed records

At byte 12288 each frame consists of a 32-bit size, that many bytes of record data (8 bytes to 16 MiB), and a digest over the record data. Starting with 32 zero bytes, hash the concatenation of the previous chain digest and each record digest. Verify both the sealed count and the final chain digest. Ignore unsealed trailing data.

Record data starts with kind and flags. Mandatory records have zero flags. For DML, positive file numbers are unique within the manifest. Register tables first, then auxiliary files, then changes.

| Kind | Remaining fields |
|---|---|
| 1 table | File number, own number, unsigned 64-bit NTFS identity, volume-relative path |
| 2 auxiliary | File number, owning table number, unsigned 64-bit NTFS identity, volume-relative path |
| 3 before-image | File number, 64-bit original length, 64-bit offset, original bytes |
| 4 original length | File number, 64-bit length before extension |

Reserve 256 through 511 for DDL and 512 through 767 for maintenance. Kinds from 32768 with flags exactly 1 are optional metadata. Include them in integrity checks even when skipped. No optional record may affect restoration, file ownership or the commit decision.

## Schema publication

Operation 2 requires minor version 1 or later and required mask 1. The target DBF hosts the coordinator even when the DBF is absent. All paths use the coordinator volume. The following records replace the DML records.

| Kind | Remaining fields |
|---|---|
| 256 replacement | Volume-relative target path, unsigned 64-bit original and replacement NTFS identities. Zero indicates absence |
| 257 snapshot | Volume-relative path, unsigned 64-bit NTFS identity, signed 64-bit original length |
| 258 snapshot bytes | Consecutive bytes of the preceding snapshot, written in chunks of up to 1 MiB |

Register DBF, FPT and CDX replacements first. Derive stage and backup paths in the same directory using `_SQLDDL` and `_SQLBAK`, the transaction GUID in N format and the target extension. Snapshots cover the affected catalog files and any detached DBF backlink. Require complete snapshot lengths before replay.

Seal and flush the manifest before installing locators and entering publishing. Move originals to backup starting with the DBF. Install the replacement DBF last. Flush the published files before recording commit. During undo, validate all original identities and acquire snapshot streams before restoring bytes. Restore the original DBF last. A committed journal keeps the replacements. Remove only identified staging and backup files, then locators and finally the coordinator. Interrupting recovery leaves the decision available for retry.

## Preparation 1.0

A separate `<owner>.xs-preparing` lease covers creation of temporary files. Its version is independent of the installed journal. Records are appended and flushed before filling the registered file. Every record has these fields in order.

| Byte offset | Meaning |
|---|---|
| 0 | ASCII XJSP |
| 4 | Record size excluding checksum |
| 8 | Preparation version 1 |
| 12 | Operation 1 or 2 |
| 16 | Transaction GUID |
| 32 | Role |
| 36 | Unsigned 64-bit NTFS file identity |
| 44 | Absolute owner path including length prefix |

Each record ends with SHA-256 over all preceding bytes of that record. Role 0 binds the lease itself and must come first. Role 1 binds the temporary coordinator. Roles 2, 3 and 4 bind the staged DBF, FPT and CDX for DDL. A CDX rebuild can register a replacement CDX. The final registration determines ownership. Derive artifact paths from the owner, role and GUID. Never use a preparation record to change a live target or backup.

The preparation owner is the first writable DBF for DML and the destination DBF for DDL. Install the coordinator before the locators and retire the lease before entering publishing. An installed journal takes precedence over preparation. If the process terminates during handover, recover the installed journal before cleaning any surviving preparation lease.

## Release checks

1. On a local fixed NTFS volume, build the release candidate with the repository compiler. Run `RunEmbeddedSqlTests.cmd Release --certify --benchmarks`. Require warning-free builds, identical case lists across targets, no skipped or failed tests, and successful benchmark runs. Record the revision, compiler, Windows and runtime versions with the results.
2. Check both writer and reader directions for .NET Framework 4.7 and .NET 8. Include interrupted preparation, DML and DDL publication, interrupted recovery, committed cleanup, cascades and concurrent readers. Investigate any timeouts, missing workers, inconsistent rows or remaining artifacts. A process crash does not simulate loss of device power.
3. Preserve `Journals/v1` as the pre-release baseline. Each writer produced eight files from three interrupted operations. The tests verify SHA-256 before rebinding paths and NTFS identities in disposable copies and recomputing dependent checksums. Preparation leaves ID 1 intact, DML restores ID 1 and DDL removes the new table. The fixed layout tests independently check the format. Never refresh expected bytes to make a failing reader pass.
4. For each release, use its own built worker. Run `./Capture-Journals.ps1 -Target net47 -Output <new-directory>` from the RDD test project in PowerShell, then repeat for `net8.0` in another new directory. Archive the inert binary files, manifest, writer version and release identifier. Never point recovery at original archives.
5. Starting with the first published archives, add each supported release as a replay source on both targets. Require successful recovery of earlier formats and rejection of unknown mandatory features or majors without changing data. Retain the reader and fixtures for every supported format. The current captures establish a development baseline only.

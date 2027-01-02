FlexFile storage and memo drivers

DBFFPT, DBFMEMO and DBFMEMOCDX delegate memo operations to FlexMemo.
FPTMemo handles FoxPro file extensions and attached cursor streams.
DBVMemo selects DBV storage. DBFMEMO and DBFMEMOCDX retain their NTX
and CDX parent drivers and construct only the DBV memo handler.

FlexValueCodec translates values and block bytes using the work area's
encoding. FlexBlob handles import, export and direct BLOB operations.
DBFBLOB shares this code and manages its own file without a DBF.
FlexArea owns block allocation, header updates and locking. AbstractMemo
closes table memo streams. An attached cursor detaches its borrowed
stream without closing it.

Recycling deleted blocks

X# tracks free space in writable FlexFile3 version 2.8 FPT and DBV files.
A native FPT can store data at byte 512 and never receives a Flex header.
The first tracked range creates two index pages. ZAP clears both roots.

Each memo handle captures the opening thread's RuntimeState options at
open or creation. Changes take effect when the memo is reopened.

RuntimeState.MemoReuse defaults to TRUE. Exclusive handles reuse free
blocks and can truncate a free tail. Shared handles track released space
for later reuse but append new allocations unless MemoReadLock is also
enabled. A file lock on a shared table does not make the handle exclusive.

With MemoReuse disabled, new allocations append and existing free-space
indexes stay intact. Blocks released in this mode remain untracked.
Reopening a file does not scan for historical holes.

Ownership and sharing

A field edit can overwrite a block that still fits. A shorter value can
return whole trailing blocks. When the pointer changes, the old block
stays allocated until the record is saved. Cancelling a pending move
frees the replacement. Transactions defer the decision until completion.
Deleting a DBF row leaves its memos available for RECALL.

Shared handles refresh free-space metadata under the memo header lock.
RuntimeState.MemoReadLock defaults to FALSE, so ordinary shared field
reads skip the extra lock and record read. With MemoReadLock enabled,
a reader refreshes the stored pointer and copies the memo under the
header lock, even when MemoReuse is disabled. An unlocked reader can
retain a stale pointer until the record is refreshed. If it encounters
a deleted block, it treats the field as empty.

Enable shared reuse only when every concurrent reader in every process
uses compatible locking. Otherwise a cached pointer can return another
record's memo.

Direct BLOB callers must keep the returned pointer and synchronize access
to it. Do not copy raw memo pointers between records or modify the file
through a separate stream.

Allocation

Each extent has two keys. The length tree orders (size, offset) for best
fit with ties broken by offset. The location tree orders (offset, size)
to find both neighbors. Offsets and sizes are in bytes, aligned to the
memo block size. The allocator checks both trees and the on-disk deleted
token before reuse. A split must leave at least eight bytes for a token.
Adjacent extents merge. Only handles allowed to reuse space can truncate
free space at the end.

The two roots are byte offsets in the Flex header at file positions 524
and 528. A page occupies 1,018 bytes rounded up to a memo block boundary.

    Bytes 0..7    Big-endian FPT type 1000 and payload length 1010
    Bytes 8..9    Little-endian flags and count. Bit 0 marks a leaf.
                  The upper 14 bits contain the key count.
    Bytes 10..    Little-endian 32-bit key pairs. Branch entries add
                  a 32-bit child offset after the child's highest key.

A page holds 126 leaf keys or 84 branch keys. Full pages split and a
split root gains a parent. Empty children are detached, single-child
roots collapse, and unused pages return to the allocator. Deleted blocks
carry type 1001 and the extent size minus the eight-byte token.

Recovery

Before writing changed pages, the allocator sets the defect flag at byte
523. It clears the flag after the changes have been written. Invalid index
paths or an interrupted index write disable reuse. Subsequent allocations
append. This can leave unused space. Never clear the flag manually.
Recreate the file from its live values to recover that space. The flag
is not a transaction journal or a guarantee against power loss.

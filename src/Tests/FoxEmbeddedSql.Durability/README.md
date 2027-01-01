# DBFVFP durability integration tests

Run `RunDurabilityTests.cmd` from the repository root in a Visual Studio Developer Command Prompt. Use a built repository compiler, the .NET Framework 4.7 targeting pack, .NET 8 runtime and SDK, and a trusted local fixed NTFS directory. Set `XscToolPath` to select the compiler directory. The controller builds the standalone Release executable for both targets with warnings treated as errors. Use `-NoBuild` only with a matching existing build.

The default run tests every combination of .NET Framework 4.7 and .NET 8 writer and reader in independent processes. The PowerShell controller owns the run directory and the kill signal. The X# executable handles one phase at a time. No xUnit, benchmark or compiler suite is invoked.

```cmd
RunDurabilityTests.cmd
RunDurabilityTests.cmd -Scenario commit -Writer net47 -Reader net8.0
RunDurabilityTests.cmd -Checkpoint record:2 -Recovery auto -Keep
RunDurabilityTests.cmd -Scenario recovery -Checkpoint restore/recover
RunDurabilityTests.cmd -Scenario fault -Checkpoint fault/locator
RunDurabilityTests.cmd -Mode random -Iterations 100 -Seed 704
RunDurabilityTests.cmd -Mode stress -Iterations 5 -Reader net47
RunDurabilityTests.cmd -Mode verify -Run <case-id> -NoBuild
```

## Coverage

- `process` waits for the selected probe and kills the paused worker externally. A missed probe, early worker exit or timeout fails the case. The default `all` includes the following groups.
- `commit` covers preparation, journal installation, entry sealing, record writes, memo and CDX publication, flushes, individual control copies, the durable decision and cleanup. The `record`, `record:2` and `record:4` cases interrupt the first, second and final record writes.
- `recovery` interrupts rollback three times at successive before-images, tests restored-state cleanup and interrupts committed cleanup twice. Each interruption starts a fresh process against the original files.
- `fault` exercises damaged journals, conflicting controls, a checksummed foreign locator, replacement or missing files, a missing directory and a sharing conflict. The harness verifies that rejected recovery leaves file contents unchanged, reverses only the injected fault and retries.
- `random` skips journal probes and races an external kill against outer commit. The seed determines memo contents and the delay. OS scheduling can change the observed point. A completed worker waits for the kill after closing its tables.
- `stress` repeats the deterministic selection with successive seeds, ten times by default.

Use `-Recovery explicit` or `-Recovery auto` to force the recovery entry point. The default alternates them across cases and uses explicit recovery for reversible faults. Checkpoint names are listed in `Get-Cases` in [Run.ps1](Run.ps1).

## Reading results

Each case starts with two free tables in separate directories on one volume. The transaction changes key 1 to 2, rewrites a multi-block memo, rolls back a nested insert of key 4, then merges two inserts of key 3 and a delete into the outer transaction. The verifier checks both tables, deletion flags, memo bytes and pointers, physical record boundaries, ascending and reverse CDX traversal and seeks. It repeats recovery, checks for residual artifacts and exercises a new rollback and durable commits.

Before opening a table the controller saves a diagnostic copy and independently reads the coordinator control checksums, generation and phase. A newer control without a matching second copy must block recovery. A published commit must survive. Undo must restore the original DBF and CDX bytes. Unreachable memo blocks can remain, so the FPT checks cover live references and contents.

The JSON Lines report under `Artifacts\Durability` contains the case ID, runtime pair, build information, seed, selected checkpoint, observed decision, expected state, retries, verification time, result and replay arguments. Supply `-Root` to change the output directory. Any unexpected result returns a nonzero exit code. An expected `blocked` result is a successful refusal to modify an ambiguous database.

Local successes are removed unless `-Keep` is set. Failures retain the case directory. For a trusted interrupted case, use `-Mode verify -Run` with its 32-character ID and the original root. This can change the live test files through recovery. It skips new fault injection and reuse writes. Never run recovery on the `before` copy, as copied files have different NTFS identities. The case ID differs from the report filename.

## Disposable Hyper-V guest

VM mode deliberately cuts power to a dedicated guest. Run only on a test host with Hyper-V PowerShell and PowerShell Direct. Never use a production guest. Prepare a running Windows VM with automatic checkpoints disabled, .NET Framework 4.7 or later, .NET 8, permission to run the scripts, and a local fixed NTFS system disk. Set the VM's Notes to exactly `DBFVFP disposable durability guest`. In the guest create `C:\DBFVFP-disposable.txt` containing only the VM GUID. Both checks are required.

From a host developer PowerShell session, use the script entry point so the credential is passed as a PowerShell object.

```powershell
$vm = Get-VM -Name 'MyDisposableDatabaseLab'
$credential = Get-Credential
.\src\Tests\FoxEmbeddedSql.Durability\Run.ps1 -Mode vm -VMId $vm.Id -Credential $credential -Writer net8.0 -Reader net47 -Checkpoint Committed.flushed
```

The host copies the selected builds to a new guest directory, records the expected baseline outside the guest, waits for the selected probe, turns the VM off, confirms it stopped and boots the same disk. It reconnects for inspection and recovery. No snapshot is restored. The report records the guest path. Guest files are retained for inspection. Use `-Scenario recovery` to interrupt guest recovery as well. VM runs exclude artificial file damage.

A guest power cut exercises loss of the guest OS and its memory. It cannot certify physical drive caches, power loss on the host or hardware that ignores flush requests. Keep hardware certification separate. DDL, database catalogs and release archive replay remain separate workloads.

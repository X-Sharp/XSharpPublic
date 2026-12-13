# RDD compatibility probe

This standalone probe compares the RDD runtime DLLs from `dev` and `Release3.1`. It builds the same probe source against each DLL set for .NET Framework 4.7 and .NET 8, creates fixtures with `dev`, and then tests cross-version reads and writes.

From the repository root, run:

```powershell
powershell -ExecutionPolicy Bypass -File src\Tests\RddCompatibilityProbe\RunCompatibilityProbe.ps1
```

The default DLL roots are `Artifacts\Release` for `dev` and `Artifacts\Compatibility\Release3.1\Artifacts\Release` for Release 3.1. The Release 3.1 DLLs are build artifacts and are not checked into the repository; build the runtime from `origin/Release3.1` first if that folder is absent. Override the roots when the DLLs are elsewhere:

```powershell
powershell -ExecutionPolicy Bypass -File src\Tests\RddCompatibilityProbe\RunCompatibilityProbe.ps1 `
  -DevRuntimeRoot C:\path\to\dev\Artifacts\Release `
  -Release31RuntimeRoot C:\path\to\Release3.1\Artifacts\Release
```

Build output, database fixtures, and per-operation logs are written to a timestamped directory under `Artifacts\Compatibility\ProbeRuns`. Differences and expected failures are printed and logged; setup, build, and baseline round-trip failures stop the run. `-SkipSlow` skips the Currency/DateTime seek and read-only append probes, which have a 10-second timeout per runtime and target framework.

The focused operations cover ordinary DBF, DBFCDX, DBFNTX, and DBFVFP free-table round trips; DBFVFP DBCs without RI metadata; Varchar trailing tabs; long field names; DEFAULT/CHECK and candidate tags; nullable and typed CDX keys; AUTOINC exhaustion; relation removal; RI metadata reads; DBC property rewrites; read-only error paths; temporary cursor rollback; and concurrent mixed-version CDX writers. The probe records whether an operation exits, throws, or stalls, and includes stage markers for duplicate candidate assignment, invalid CHECK values, and long-name index opening. RI trigger enforcement remains unverified because the fixture generator cannot persist the stock insert-trigger property through the public DBC API. Results and migration guidance are summarized in [the test README](../../Runtime/XSharp.EmbeddedSQL.Tests/README.md#x-release-31-runtime-compatibility).

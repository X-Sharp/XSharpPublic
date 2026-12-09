param(
    [string]$DevRuntimeRoot,
    [string]$Release31RuntimeRoot,
    [string]$ResultsRoot,
    [switch]$SkipSlow
)

$ErrorActionPreference = 'Stop'
$repoRoot = (Resolve-Path (Join-Path $PSScriptRoot '..\..\..')).Path
if ([string]::IsNullOrWhiteSpace($DevRuntimeRoot)) {
    $DevRuntimeRoot = Join-Path $repoRoot 'Artifacts\Release'
}
if ([string]::IsNullOrWhiteSpace($Release31RuntimeRoot)) {
    $Release31RuntimeRoot = Join-Path $repoRoot 'Artifacts\Compatibility\Release3.1\Artifacts\Release'
}
if ([string]::IsNullOrWhiteSpace($ResultsRoot)) {
    $ResultsRoot = Join-Path $repoRoot 'Artifacts\Compatibility\ProbeRuns'
}

$runRoot = Join-Path $ResultsRoot (Get-Date -Format 'yyyyMMdd-HHmmss')
$logRoot = Join-Path $runRoot 'Logs'
$fixtureRoot = Join-Path $runRoot 'Fixtures'
$projectRoot = $PSScriptRoot
$probeBuilds = @{}
$featureBuilds = @{}
New-Item -ItemType Directory -Force -Path $logRoot | Out-Null

function Build-Helper([string]$projectName, [string]$runtimeName, [string]$runtimeRoot, [string]$tfm) {
    $runtimePath = Join-Path $runtimeRoot $tfm
    foreach ($assembly in @('XSharp.Core.dll', 'XSharp.Rdd.dll', 'XSharp.RT.dll', 'XSharp.Data.dll', 'XSharp.VFP.dll', 'XSharp.MacroCompiler.dll')) {
        if (!(Test-Path -LiteralPath (Join-Path $runtimePath $assembly))) {
            throw "Missing $assembly under $runtimePath"
        }
    }

    $projectPath = Join-Path $projectRoot $projectName
    $buildName = [IO.Path]::GetFileNameWithoutExtension($projectName)
    $outputPath = Join-Path $runRoot "Build\$runtimeName\$buildName\$tfm"
    $intermediatePath = Join-Path $runRoot "Obj\$runtimeName\$buildName\$tfm"
    New-Item -ItemType Directory -Force -Path $outputPath, $intermediatePath | Out-Null
    $outputArgument = $outputPath + [IO.Path]::DirectorySeparatorChar
    $intermediateArgument = $intermediatePath + [IO.Path]::DirectorySeparatorChar

    Write-Host "Building $buildName against $runtimeName ($tfm)"
    & dotnet build $projectPath --configuration Release --framework $tfm --nologo --verbosity minimal `
        -p:NuGetAudit=false "-p:RuntimePath=$runtimePath" "-p:OutputPath=$outputArgument" `
        "-p:BaseIntermediateOutputPath=$intermediateArgument" `
        "-p:MSBuildProjectExtensionsPath=$intermediateArgument" -p:AppendTargetFrameworkToOutputPath=false |
        ForEach-Object { Write-Host $_ }
    if ($LASTEXITCODE -ne 0) {
        throw "Build failed for $buildName against $runtimeName ($tfm)"
    }
    return $outputPath
}

function Quote-Argument([string]$value) {
    return '"' + $value.Replace('"', '\"') + '"'
}

function Start-LoggedProcess([string]$executable, [string]$argumentLine) {
    $startInfo = New-Object System.Diagnostics.ProcessStartInfo
    $startInfo.FileName = $executable
    $startInfo.Arguments = $argumentLine
    $startInfo.WorkingDirectory = $repoRoot
    $startInfo.UseShellExecute = $false
    $startInfo.CreateNoWindow = $true
    $startInfo.RedirectStandardOutput = $true
    $startInfo.RedirectStandardError = $true
    $process = New-Object System.Diagnostics.Process
    $process.StartInfo = $startInfo
    if (!$process.Start()) {
        throw "Could not start $executable"
    }
    return [pscustomobject]@{
        Process = $process
        Stdout = $process.StandardOutput.ReadToEndAsync()
        Stderr = $process.StandardError.ReadToEndAsync()
    }
}

function Finish-LoggedProcess($child, [int]$timeoutMs) {
    $finished = $child.Process.WaitForExit($timeoutMs)
    if (!$finished) {
        $child.Process.Kill()
        $child.Process.WaitForExit()
    }
    $child.Process.Refresh()
    return [pscustomobject]@{
        ExitCode = if ($finished) { [string]$child.Process.ExitCode } else { 'TIMEOUT' }
        TimedOut = !$finished
        Stdout = $child.Stdout.Result
        Stderr = $child.Stderr.Result
    }
}

function Invoke-Program([string]$label, [string]$runtimeName, [string]$tfm, [string]$kind, [string[]]$programArgs, [int]$timeoutMs = 10000) {
    if ($kind -eq 'Features') {
        $programPath = $featureBuilds[$tfm]
        $assemblyName = if ($tfm -eq 'net8.0') { 'CompatibilityFeatures.dll' } else { 'CompatibilityFeatures.exe' }
    } else {
        $programPath = $probeBuilds["$runtimeName/$tfm"]
        $assemblyName = if ($tfm -eq 'net8.0') { 'CompatibilityProbe.dll' } else { 'CompatibilityProbe.exe' }
    }
    $assemblyPath = Join-Path $programPath $assemblyName
    if (!(Test-Path -LiteralPath $assemblyPath)) {
        throw "Missing probe executable $assemblyPath"
    }

    $stdoutPath = Join-Path $logRoot (([Guid]::NewGuid().ToString('N')) + '.stdout.txt')
    $stderrPath = Join-Path $logRoot (([Guid]::NewGuid().ToString('N')) + '.stderr.txt')
    $executable = $assemblyPath
    $arguments = @($programArgs)
    if ($tfm -eq 'net8.0') {
        $executable = 'dotnet'
        $arguments = @($assemblyPath) + $arguments
    }
    $argumentLine = ($arguments | ForEach-Object { Quote-Argument ([string]$_) }) -join ' '
    $child = Start-LoggedProcess $executable $argumentLine
    $result = Finish-LoggedProcess $child $timeoutMs
    [IO.File]::WriteAllText($stdoutPath, $result.Stdout)
    [IO.File]::WriteAllText($stderrPath, $result.Stderr)
    Write-Host "[$label] exit=$($result.ExitCode)"
    if ($result.Stdout) { $result.Stdout -split "`r?`n" | ForEach-Object { if ($_){ Write-Host $_ } } }
    if ($result.Stderr) { $result.Stderr -split "`r?`n" | ForEach-Object { if ($_){ Write-Host $_ } } }
    $script:lastProbeResult = [pscustomobject]@{ ExitCode = $result.ExitCode; TimedOut = $result.TimedOut }
}

function Invoke-PassingProbe([string]$label, [string]$runtimeName, [string]$tfm, [string[]]$programArgs, [string]$kind = 'Probe') {
    Invoke-Program $label $runtimeName $tfm $kind $programArgs
    $result = $script:lastProbeResult
    if ($result.TimedOut -or $result.ExitCode -ne '0') {
        throw "Expected probe operation to pass: $label"
    }
}

function Copy-TableCase([string]$caseName, [string]$sourceTable) {
    $destination = Join-Path $runRoot "Cases\$caseName"
    New-Item -ItemType Directory -Force -Path $destination | Out-Null
    $sourceDirectory = Split-Path -Parent $sourceTable
    $baseName = [IO.Path]::GetFileNameWithoutExtension($sourceTable)
    foreach ($extension in @('.dbf', '.cdx', '.ntx', '.fpt', '.dbt')) {
        $source = Join-Path $sourceDirectory ($baseName + $extension)
        if (Test-Path -LiteralPath $source) {
            Copy-Item -LiteralPath $source -Destination $destination -Force
        }
    }
    return Join-Path $destination ([IO.Path]::GetFileName($sourceTable))
}

function Copy-FolderCase([string]$caseName, [string]$sourceFolder) {
    $destination = Join-Path $runRoot "Cases\$caseName"
    New-Item -ItemType Directory -Force -Path $destination | Out-Null
    Get-ChildItem -LiteralPath $sourceFolder -File | ForEach-Object {
        Copy-Item -LiteralPath $_.FullName -Destination $destination -Force
    }
    return $destination
}

function Get-FixtureTable([string]$folder, [string]$name) {
    return Join-Path $folder $name
}

function Start-Worker([string]$runtimeName, [string]$tfm, [string]$tablePath, [string]$workerId) {
    $programPath = $probeBuilds["$runtimeName/$tfm"]
    $assemblyName = if ($tfm -eq 'net8.0') { 'CompatibilityProbe.dll' } else { 'CompatibilityProbe.exe' }
    $assemblyPath = Join-Path $programPath $assemblyName
    $stdoutPath = Join-Path $logRoot "$runtimeName-$tfm-worker$workerId.stdout.txt"
    $stderrPath = Join-Path $logRoot "$runtimeName-$tfm-worker$workerId.stderr.txt"
    $arguments = @('LOCKAPPEND', 'DBFCDX', $tablePath, $workerId, '25')
    $executable = $assemblyPath
    if ($tfm -eq 'net8.0') {
        $executable = 'dotnet'
        $arguments = @($assemblyPath) + $arguments
    }
    $argumentLine = ($arguments | ForEach-Object { Quote-Argument ([string]$_) }) -join ' '
    $worker = Start-LoggedProcess $executable $argumentLine
    $worker | Add-Member -NotePropertyName StdoutPath -NotePropertyValue $stdoutPath
    $worker | Add-Member -NotePropertyName StderrPath -NotePropertyValue $stderrPath
    return $worker
}

foreach ($tfm in @('net47', 'net8.0')) {
    $probeBuilds["Current/$tfm"] = Build-Helper 'RddCompatibilityProbe.xsproj' 'Current' $DevRuntimeRoot $tfm
    $probeBuilds["Release31/$tfm"] = Build-Helper 'RddCompatibilityProbe.xsproj' 'Release31' $Release31RuntimeRoot $tfm
    $featureBuilds[$tfm] = Build-Helper 'Features.xsproj' 'Current' $DevRuntimeRoot $tfm
}

$null = Invoke-Program 'create dev fixtures' 'Current' 'net8.0' 'Features' @($fixtureRoot) 30000
$fixtureResult = $script:lastProbeResult
if ($fixtureResult.TimedOut -or $fixtureResult.ExitCode -ne '0') {
    throw 'Could not create the compatibility fixtures'
}

# Exercise ordinary table and index round trips with either runtime as creator and writer.
foreach ($tfm in @('net47', 'net8.0')) {
    foreach ($driver in @('DBF', 'DBFCDX', 'DBFNTX', 'DBFVFP')) {
        foreach ($writer in @('Current', 'Release31')) {
            $reader = if ($writer -eq 'Current') { 'Release31' } else { 'Current' }
            $caseName = "Baseline-$driver-$writer-$tfm"
            $case = Join-Path $runRoot "Cases\$caseName"
            New-Item -ItemType Directory -Force -Path $case | Out-Null
            $table = Join-Path $case "$driver.dbf"
            Invoke-PassingProbe "$case create" $writer $tfm @('CREATE', $driver, $table)
            Invoke-PassingProbe "$case cross-read" $reader $tfm @('VERIFY', $driver, $table)
            Invoke-PassingProbe "$case cross-write" $reader $tfm @('VERIFYAPPEND', $driver, $table)
            Invoke-PassingProbe "$case verify cross-write" $writer $tfm @('VERIFY3', $driver, $table)
        }
    }
}

# DBC without RI metadata: both runtime lines read and append to a dev-created catalog.
foreach ($tfm in @('net47', 'net8.0')) {
    foreach ($writer in @('Current', 'Release31')) {
        $reader = if ($writer -eq 'Current') { 'Release31' } else { 'Current' }
        $case = Copy-FolderCase "NoRi-$writer-$tfm" (Join-Path $fixtureRoot 'NoRi')
        $table = Join-Path $case 'NoRiRows.DBF'
        $dbc = Join-Path $case 'NoRiCatalog.dbc'
        Invoke-PassingProbe "NoRi $writer/$tfm cross-read" $reader $tfm @('VERIFY', 'DBFVFP', $table, $dbc)
        Invoke-PassingProbe "NoRi $writer/$tfm cross-write" $writer $tfm @('VERIFYAPPEND', 'DBFVFP', $table, $dbc)
        Invoke-PassingProbe "NoRi $writer/$tfm verify cross-write" $reader $tfm @('VERIFY3', 'DBFVFP', $table, $dbc)
    }
}

# Focused RDD and CDX risks documented in the FoxEmbeddedSql test README.
foreach ($tfm in @('net47', 'net8.0')) {
    foreach ($runtime in @('Current', 'Release31')) {
        $tag = "$runtime-$tfm"
        $aux = Join-Path $fixtureRoot 'Aux'
        $features = Join-Path $fixtureRoot 'Features'

        $table = Copy-TableCase "$tag-Tail" (Get-FixtureTable $aux 'tail_rows.DBF')
        Invoke-Program "$tag Varchar trailing tab" $runtime $tfm 'Probe' @('TAILVERIFY', 'DBFVFP', $table)

        $table = Copy-TableCase "$tag-Nullable" (Get-FixtureTable $aux 'nullable_keys.DBF')
        Invoke-Program "$tag nullable CDX seek" $runtime $tfm 'Probe' @('NULLSEEK', 'DBFVFP', $table)

        $table = Copy-TableCase "$tag-FreeCandidate" (Get-FixtureTable $aux 'free_candidate.DBF')
        Invoke-Program "$tag free candidate duplicate" $runtime $tfm 'Probe' @('FREECANDIDATEDUP', 'DBFVFP', $table)

        $table = Copy-TableCase "$tag-CurrencyDateTime" (Get-FixtureTable $aux 'typed_keys.DBF')
        if (!$SkipSlow) {
            Invoke-Program "$tag Currency/DateTime seeks" $runtime $tfm 'Probe' @('TYPEKEYVERIFY', 'DBFVFP', $table) 10000
        }

        $table = Copy-TableCase "$tag-AutoOverflow" (Get-FixtureTable $features 'auto_limit.DBF')
        Invoke-Program "$tag AUTOINC exhaustion" $runtime $tfm 'Probe' @('AUTOOVERFLOW', 'DBFVFP', $table)

        $case = Copy-FolderCase "$tag-ParentDrop" (Join-Path $fixtureRoot 'RI')
        Invoke-Program "$tag parent drop with relation" $runtime $tfm 'Probe' @('DROP_PARENT', 'DBFVFP', (Join-Path $case 'ri_parent.DBF'), (Join-Path $case 'RiCatalog.dbc'))

        $case = Copy-FolderCase "$tag-RIMetadata" (Join-Path $fixtureRoot 'RI')
        Invoke-Program "$tag RI metadata read" $runtime $tfm 'Probe' @('RIMETAVERIFY', 'DBFVFP', (Join-Path $case 'ri_child.DBF'), (Join-Path $case 'RiCatalog.dbc'))

        $case = Copy-FolderCase "$tag-FeatureCatalog" $features
        $dbc = Join-Path $case 'FeatureCatalog.dbc'
        $keyTable = Join-Path $case 'keytable.DBF'
        Invoke-Program "$tag long indexed field read" $runtime $tfm 'Probe' @('FEATUREVERIFY', 'DBFVFP', $keyTable, $dbc)

        $table = Copy-TableCase "$tag-LongPlain" (Get-FixtureTable $features 'long_plain.DBF')
        Invoke-Program "$tag long unindexed field read" $runtime $tfm 'Probe' @('LONGVERIFY', 'DBFVFP', $table)

        $table = Copy-TableCase "$tag-LongKeys" (Get-FixtureTable $features 'long_keys.DBF')
        Invoke-Program "$tag free-table long-name CDX open" $runtime $tfm 'Probe' @('LONGKEYVERIFY', 'DBFVFP', $table) 5000

        $case = Copy-FolderCase "$tag-ShortCandidate" $features
        Invoke-Program "$tag DBC candidate duplicate" $runtime $tfm 'Probe' @('CANDIDATEDUPLICATE', 'DBFVFP', (Join-Path $case 'short_keys.DBF'), (Join-Path $case 'FeatureCatalog.dbc')) 5000

        foreach ($writer in @('Current', 'Release31')) {
            $reader = if ($writer -eq 'Current') { 'Release31' } else { 'Current' }
            $candidateCase = Copy-FolderCase "$tag-ShortCandidateAppend-$writer" $features
            $candidateTable = Join-Path $candidateCase 'short_keys.DBF'
            $candidateDbc = Join-Path $candidateCase 'FeatureCatalog.dbc'
            Invoke-Program "$tag DBC candidate normal append $writer" $writer $tfm 'Probe' @('CANDIDATEAPPEND', 'DBFVFP', $candidateTable, $candidateDbc)
            Invoke-Program "$tag DBC candidate verify $reader" $reader $tfm 'Probe' @('CANDIDATEVERIFY3', 'DBFVFP', $candidateTable, $candidateDbc)
        }

        $case = Copy-FolderCase "$tag-FeatureCheck" $features
        $ruleTable = Join-Path $case 'rule_rows.DBF'
        $ruleDbc = Join-Path $case 'FeatureCatalog.dbc'
        Invoke-Program "$tag DEFAULT/CHECK initial rows" $runtime $tfm 'Probe' @('RULEVERIFY', 'DBFVFP', $ruleTable, $ruleDbc)
        Invoke-Program "$tag CHECK invalid append" $runtime $tfm 'Probe' @('RULEBADAPPEND', 'DBFVFP', $ruleTable, $ruleDbc) 5000

        foreach ($writer in @('Current', 'Release31')) {
            $reader = if ($writer -eq 'Current') { 'Release31' } else { 'Current' }
            $case = Copy-FolderCase "$tag-RuleAppend-$writer" $features
            $ruleTable = Join-Path $case 'rule_rows.DBF'
            $ruleDbc = Join-Path $case 'FeatureCatalog.dbc'
            Invoke-Program "$tag DEFAULT append $writer" $writer $tfm 'Probe' @('RULEAPPEND', 'DBFVFP', $ruleTable, $ruleDbc)
            Invoke-Program "$tag DEFAULT verify $reader" $reader $tfm 'Probe' @('RULEVERIFY3', 'DBFVFP', $ruleTable, $ruleDbc)
        }

        foreach ($writer in @('Current', 'Release31')) {
            $reader = if ($writer -eq 'Current') { 'Release31' } else { 'Current' }
            $appendCase = Copy-FolderCase "$tag-LongDbcAppend-$writer" $features
            $appendTable = Join-Path $appendCase 'keytable.DBF'
            $appendDbc = Join-Path $appendCase 'FeatureCatalog.dbc'
            Invoke-Program "$tag DBC long-name index append $writer" $writer $tfm 'Probe' @('FEATUREAPPEND', 'DBFVFP', $appendTable, $appendDbc)
            Invoke-Program "$tag DBC long-name index verify $reader" $reader $tfm 'Probe' @('FEATUREVERIFY3', 'DBFVFP', $appendTable, $appendDbc)
        }

        $case = Copy-FolderCase "$tag-DBCRewrite" $features
        Invoke-Program "$tag DBC property rewrite" $runtime $tfm 'Probe' @('DBC_REWRITE', 'DBFVFP', (Join-Path $case 'keytable.DBF'), (Join-Path $case 'FeatureCatalog.dbc'))
        Invoke-Program "$tag DBC property verify" 'Current' $tfm 'Probe' @('DBC_VERIFY', 'DBFVFP', (Join-Path $case 'keytable.DBF'), (Join-Path $case 'FeatureCatalog.dbc'))

        if (!$SkipSlow) {
            $readOnlyCase = Join-Path $runRoot "Cases\$tag-ReadOnly"
            New-Item -ItemType Directory -Force -Path $readOnlyCase | Out-Null
            $readOnlyTable = Join-Path $readOnlyCase 'readonly.dbf'
            Invoke-PassingProbe "$tag read-only fixture create" 'Current' $tfm @('CREATE', 'DBFCDX', $readOnlyTable)
            Get-ChildItem -LiteralPath $readOnlyCase -File | ForEach-Object { $_.IsReadOnly = $true }
            Invoke-Program "$tag read-only append error" $runtime $tfm 'Probe' @('READONLY', 'DBFCDX', $readOnlyTable) 10000
        }
    }
}

# A candidate-tag rollback changes only temporary cursor state.
foreach ($tfm in @('net47', 'net8.0')) {
    Invoke-PassingProbe "cursor candidate rollback Current/$tfm" 'Current' $tfm @('CURSORROLLBACK') 'Features'
}

# Exercise mixed-runtime CDX writers under process-level locking.
foreach ($tfm in @('net47', 'net8.0')) {
    $case = Join-Path $runRoot "Cases\MixedWriter-$tfm"
    New-Item -ItemType Directory -Force -Path $case | Out-Null
    $table = Join-Path $case 'table.dbf'
    Invoke-PassingProbe "mixed writer fixture $tfm" 'Current' $tfm @('CREATE', 'DBFCDX', $table)
    $oldProcess = Start-Worker 'Release31' $tfm $table '1'
    $currentProcess = Start-Worker 'Current' $tfm $table '2'
    $oldResult = Finish-LoggedProcess $oldProcess 30000
    $currentResult = Finish-LoggedProcess $currentProcess 30000
    [IO.File]::WriteAllText($oldProcess.StdoutPath, $oldResult.Stdout)
    [IO.File]::WriteAllText($oldProcess.StderrPath, $oldResult.Stderr)
    [IO.File]::WriteAllText($currentProcess.StdoutPath, $currentResult.Stdout)
    [IO.File]::WriteAllText($currentProcess.StderrPath, $currentResult.Stderr)
    Write-Host "[mixed writers $tfm] old=$($oldResult.ExitCode); current=$($currentResult.ExitCode)"
    foreach ($line in @($oldResult.Stdout, $oldResult.Stderr, $currentResult.Stdout, $currentResult.Stderr)) {
        if ($line) { $line -split "`r?`n" | ForEach-Object { if ($_){ Write-Host $_ } } }
    }
    Invoke-Program "mixed writers verify $tfm" 'Current' $tfm 'Probe' @('LOCKVERIFY', 'DBFCDX', $table, '25')
}

Write-Host "Probe files and logs: $runRoot"

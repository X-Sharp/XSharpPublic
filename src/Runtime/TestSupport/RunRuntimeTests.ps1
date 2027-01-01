# Both command files use the same build and verification steps.
$all = 'Core','RDD','VFP','EmbeddedSQL'
$selected = @()
$coverage = $false
$Configuration = 'Release'
$Stress = $Benchmarks = $Certify = $false
foreach ($option in $args) {
    switch ($option) {
        '--sql-coverage' { $coverage = $true }
        { $_ -in $all } { $selected += $_ }
        'Debug' { $Configuration = 'Debug' }
        'Release' { $Configuration = 'Release' }
        '--stress' { $Stress = $true }
        '--benchmarks' { $Benchmarks = $true }
        '--certify' { $Certify = $true }
        default { throw "Unknown option $option" }
    }
}
$ErrorActionPreference = 'Stop'
$selected = @($selected | Select-Object -Unique)
if ($selected.Count -eq 0) { $selected = $all }
if ($coverage -and $selected.Count -ne 4) { throw 'Use RunRuntimeTests.cmd to select individual projects.' }
if (($Certify -or $Stress) -and $selected.Count -ne 4) { throw 'Certification and stress runs require all four projects.' }
$root = (Resolve-Path "$PSScriptRoot\..\..\..").Path
$logs = Join-Path $root ("Artifacts\SqlCertification\" + (Get-Date -Format 'yyyyMMdd-HHmmss'))
New-Item -ItemType Directory -Path $logs -Force | Out-Null
$compiler = $env:XscToolPath
if (!$compiler) {
    $compiler = Get-ChildItem "$root\Artifacts\bin\xsc\*\net472\xsc.exe" -File |
        Sort-Object LastWriteTimeUtc -Descending | Select-Object -First 1 -ExpandProperty DirectoryName
}
if (!(Test-Path -LiteralPath "$compiler\xsc.exe")) { throw "Build the repository compiler first or set XscToolPath." }
if (!(dotnet --list-runtimes | Select-String '^Microsoft.NETCore.App 8\.')) { throw 'Install the .NET 8 runtime.' }
$msbuild = Get-Command msbuild.exe -ErrorAction SilentlyContinue
if (!$msbuild) { throw 'Use a Visual Studio Developer Command Prompt with MSBuild.' }
$base = Join-Path $root 'src\Tests\FoxEmbeddedSql'
$tfms = 'net47','net8.0'

function Invoke-SqlBuild([string]$project) {
    $projectFile = "$root\src\Runtime\XSharp.$project.Tests\XSharp.$project.Tests.xsproj"
    if ($project -eq 'Benchmarks') { $projectFile = "$base.Benchmarks\FoxEmbeddedSql.Benchmarks.xsproj" }
    & $msbuild.Source $projectFile /restore /m /nr:false /v:m /nologo /warnAsError "/p:Configuration=$Configuration" "/p:XscToolPath=$compiler" /p:UseSharedCompilation=false /p:RestoreSources=https://api.nuget.org/v3/index.json |
        Tee-Object -FilePath "$logs\$project.log"
    if ($LASTEXITCODE -ne 0) { throw "Build failed for $project" }
}

function Confirm-SqlBinaries([string]$tfm) {
    $extension = if ($tfm -eq 'net47') {'exe'} else {'dll'}
    foreach ($file in "FoxEmbeddedSql.TransactionWorker.$extension", 'XSharp.Core.dll', 'XSharp.Rdd.dll', 'XSharp.VFP.dll') {
        $hash = (Get-FileHash -LiteralPath "$base.TransactionWorker\bin\$Configuration\$tfm\$file").Hash
        $folders = @("$root\Artifacts\$Configuration\$tfm")
        if ($Benchmarks -or $coverage) { $folders += "$base.Benchmarks\bin\$Configuration\$tfm" }
        foreach ($folder in $folders) {
            if ((Get-FileHash -LiteralPath "$folder\$file").Hash -ne $hash) {
                throw "Mismatched $file in $folder on $tfm"
            }
        }
        "$tfm $file $hash" | Add-Content "$logs\binaries.txt"
    }
}

function Invoke-SqlSuite([string]$project, [string]$tfm, [string]$label, [string]$filter) {
    $assembly = "$root\Artifacts\$Configuration\$tfm\XSharp.$project.Tests.dll"
    $name = "$tfm-$label-$project"
    $options = @("/ResultsDirectory:$logs", "/Logger:trx;LogFileName=$name.trx")
    if ($filter) { $options += "/TestCaseFilter:$filter" }
    & dotnet vstest $assembly @options | Tee-Object -FilePath "$logs\$name.log"
    if ($LASTEXITCODE -ne 0) { throw "Failed $name" }
    [xml]$result = Get-Content -LiteralPath "$logs\$name.trx" -Raw
    $counts = $result.TestRun.ResultSummary.Counters
    if ([int]$counts.passed -le 0 -or $counts.passed -ne $counts.total) { throw "Missing or skipped tests in $name" }
    $cases = $result.TestRun.Results.UnitTestResult.testName | Sort-Object
    foreach ($suite in $required[$project]) {
        if (!($cases -match $suite)) { throw "$suite missing from $name" }
    }
    $cases | Set-Content "$logs\$name.cases"
    if ($tfm -eq 'net8.0' -and (Compare-Object (Get-Content "$logs\net47-$label-$project.cases") $cases)) {
        throw "Different discovery between targets for $label"
    }
    $summary = "$name passed $($counts.passed)"
    $summary | Add-Content "$logs\summary.txt" -Encoding UTF8
    Write-Host $summary
}

$required = @{
    Core = 'DurableFormatReference'
    RDD = 'CapturedJournals','GenericLayout'
    VFP = 'DurableCrash','DurableCascadeCrash'
    EmbeddedSQL = 'DurableSchemaCrash','ConcurrentSqlSnapshots','sql-constraints'
}

function Invoke-Suites([string]$label) {
    foreach ($tfm in $tfms) {
        if ($label -eq 'mixed') {
            $peer = if ($tfm -eq 'net47') {'net8.0'} else {'net47'}
            $env:XSHARP_SQL_PEER = "$base.TransactionWorker\bin\$Configuration\$peer"
        }
        foreach ($project in $selected) {
            $filter = ''
            if ($label -ne 'standard') {
                $filter = 'Verification=Durability'
                if ($Stress -and $label -eq 'stress') { $filter += '|Verification=Differential' }
            } elseif ($coverage -and $project -ne 'EmbeddedSQL') {
                $filter = 'Suite=EmbeddedSQL'
            }
            Invoke-SqlSuite $project $tfm $label $filter
        }
    }
    $env:XSHARP_SQL_PEER = $null
}

$previous = @($env:XSHARP_SQL_PEER, $env:XSHARP_TXN_STRESS, $env:XSHARP_SQL_STRESS)
try {
    $env:XSHARP_SQL_PEER = $null
    $env:XSHARP_TXN_STRESS = $null
    $env:XSHARP_SQL_STRESS = $null
    Write-Host "Compiler $compiler. Logs $logs"
    "$Configuration, $([Environment]::OSVersion), compiler $compiler" | Set-Content "$logs\summary.txt" -Encoding UTF8
    dotnet --info | Set-Content "$logs\dotnet.txt"
    foreach ($project in $selected) { Invoke-SqlBuild $project }
    if ($coverage -or $Benchmarks) { Invoke-SqlBuild Benchmarks }
    if ('VFP' -in $selected -or 'EmbeddedSQL' -in $selected) {
        foreach ($tfm in $tfms) { Confirm-SqlBinaries $tfm }
    }
    Invoke-Suites 'standard'
    if ($Certify) { Invoke-Suites 'mixed' }
    if ($Stress -or $Certify) {
        $env:XSHARP_TXN_STRESS = '1'
        if ($Stress) { $env:XSHARP_SQL_STRESS = '1' }
        Invoke-Suites 'stress'
    }
    if ($Benchmarks) {
        foreach ($tfm in $tfms) {
            $program = "$base.Benchmarks\bin\$Configuration\$tfm\FoxEmbeddedSql.Benchmarks"
            foreach ($scenario in 'Durable','TransactionBatchCommit') {
                $options = @('--filter',$scenario,'--warmup','1','--iterations','5')
                if ($tfm -eq 'net47') { & "$program.exe" @options | Tee-Object "$logs\$tfm-$scenario.log" }
                else { & dotnet "$program.dll" @options | Tee-Object "$logs\$tfm-$scenario.log" }
                if ($LASTEXITCODE -ne 0) { throw "$tfm $scenario failed" }
            }
        }
    }
} finally {
    $env:XSHARP_SQL_PEER, $env:XSHARP_TXN_STRESS, $env:XSHARP_SQL_STRESS = $previous
}

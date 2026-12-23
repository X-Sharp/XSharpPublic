[CmdletBinding()]
param(
    [ValidateSet('process','random','stress','vm','verify')][string]$Mode = 'process',
    [ValidateSet('all','commit','recovery','fault')][string]$Scenario = 'all',
    [string]$Checkpoint,
    [ValidateSet('alternate','auto','explicit')][string]$Recovery = 'alternate',
    [ValidateSet('net47','net8.0','both')][string]$Writer = 'both',
    [ValidateSet('net47','net8.0','both')][string]$Reader = 'both',
    [ValidateRange(1,100000)][int]$Iterations = 1,
    [ValidateRange(0,2000000000)][int]$Seed = 12345,
    [string]$Root,
    [string]$Run,
    [switch]$Keep,
    [switch]$NoBuild,
    [guid]$VMId,
    [pscredential]$Credential
)
$ErrorActionPreference = 'Stop'
if (!$Root) { $Root = "$PSScriptRoot\..\..\..\Artifacts\Durability" }
$root = [IO.Path]::GetFullPath($Root)
$repo = (Resolve-Path "$PSScriptRoot\..\..\..").Path
$compiler = $env:XscToolPath
if (!$compiler) {
    $compiler = Get-ChildItem "$repo\Artifacts\bin\xsc\*\net472\xsc.exe" |
        Sort-Object LastWriteTimeUtc -Descending | Select-Object -First 1 -ExpandProperty DirectoryName
}
if (!$NoBuild) {
    if (!(Test-Path "$compiler\xsc.exe")) { throw 'Set XscToolPath to the repository compiler directory.' }
    & msbuild.exe "$PSScriptRoot\FoxEmbeddedSql.Durability.xsproj" /restore /m /nr:false /v:m /nologo /warnAsError /p:Configuration=Release "/p:XscToolPath=$compiler" /p:UseSharedCompilation=false /p:RestoreSources=https://api.nuget.org/v3/index.json
    if ($LASTEXITCODE) { throw 'Build failed' }
}

function Invoke-Phase($item,[string]$action) {
    if ($Mode -eq 'vm') { Invoke-GuestPhase $item $action }
    else { & "$PSScriptRoot\Phase.ps1" $item $action }
}

function Get-Expected($item) {
    $observed = $item.Decision
    if ($item.Point -eq 'random' -or ($Mode -eq 'vm' -and $item.Point -match '^Committed\.[012]$')) {
        switch ($observed) {
            'committed' { return 'new' }
            'ambiguous' { return 'blocked' }
            'invalid' { throw 'Invalid persistent decision' }
            'absent' {
                if ($item.Point -ne 'random') { throw 'Missing coordinator' }
                # The worker may have finished removing the journal before the kill.
                $dbf = [IO.File]::ReadAllBytes("$($item.Directory)\data\first_rows.dbf")
                if ([BitConverter]::ToInt32($dbf,4) -eq 2) { return 'new' }
            }
        }
        return 'old'
    }
    if ($item.Point -eq 'Committed.0') {
        if ($observed -ne 'ambiguous') { throw "Expected a lone newer copy, found $observed" }
        return 'blocked'
    }
    if ($item.Point -match '^(Committed\.|marker.deleted|cleanup|memo.delete|truncate)') {
        if ($observed -ne 'committed' -and !($item.Point -eq 'memo.delete' -and $observed -eq 'absent')) {
            throw "Lost commit decision ($observed)"
        }
        return 'new'
    }
    if ($item.Point -eq 'decision') {
        $required = if ($item.Restore -and $item.Restore -ne 'recover') { 'restored' } else { 'publishing' }
        if ($observed -ne $required) { throw "Expected $required, found $observed" }
    }
    if ($observed -notin 'absent','preparing','publishing','restored') { throw "Unexpected decision $observed" }
    return 'old'
}

function Get-Cases {
    if ($Mode -eq 'random') { 'random'; return }
    if ($Scenario -in 'all','commit') {
        'prepare.0','prepare.1','initialize','coordinator.moved','marker.staged','marker.created',
        'append','append.checksum','seal','memo.flush','record','record:2','record:4','header','eof',
        'dbf.flush','cdx.pages','cdx.root','cdx.flush','data.flushed','decision','Committed.0',
        'Committed.1','Committed.2','Committed.flushed','memo.delete','cleanup','marker.deleted','truncate'
    }
    if ($Scenario -in 'all','recovery') { 'restore/recover','restore/Restored.flushed','restore/cleanup','restore/marker.deleted','finish/marker.deleted' }
    if ($Scenario -in 'all','fault' -and $Mode -ne 'vm') {
        'fault/checksum','fault/truncate','fault/conflict','fault/locator','fault/replace','fault/missing','fault/directory','fault/lock'
    }
}
function Get-Targets($target) {
    if ($target -eq 'both') { 'net47','net8.0' } else { $target }
}

if ($Mode -eq 'verify') {
    if ($Run -notmatch '^[a-f0-9]{32}$') { throw 'Specify a local run ID' }
    $item = Get-Content -Raw -LiteralPath "$root\$Run\case.json" | ConvertFrom-Json
    if ($item.Directory -ne "$root\$Run" -or $item.Mode -eq 'vm' -or $item.Id -ne $Run) { throw 'Invalid local run' }
    if (!$item.Expected) {
        $item.Decision = Invoke-Phase $item inspect
        $item.Expected = Get-Expected $item
    }
    if ($item.Expected -notin 'new','old','blocked') { throw 'Invalid expected state' }
    $item.Fault = ''
    $item.Mode = 'verify'
    Invoke-Phase $item verify
    return
}
$cases = @(Get-Cases | Where-Object { !$Checkpoint -or $_ -eq $Checkpoint })
if (!$cases.Count) { throw 'No matching checkpoints' }
if ($Mode -eq 'stress' -and !$PSBoundParameters.ContainsKey('Iterations')) { $Iterations = 10 }
$sessionId = [guid]::NewGuid().ToString('N')
$null = [IO.Directory]::CreateDirectory($root)
$report = "$root\$sessionId.jsonl"
$targets = @(Get-Targets $Writer) + @(Get-Targets $Reader) | Select-Object -Unique
$versions = @{}
foreach ($target in $targets) {
    $dll = "$PSScriptRoot\bin\Release\$target\XSharp.Core.dll"
    $versions[$target] = [Reflection.AssemblyName]::GetAssemblyName($dll).Version.ToString() + '/' + (Get-FileHash $dll).Hash
}
$versions.compiler = if (Test-Path "$compiler\xsc.exe") { (Get-Item "$compiler\xsc.exe").VersionInfo.FileVersion }
$versions.os = [Environment]::OSVersion.VersionString
$versions.dotnet = @(dotnet --list-runtimes | Where-Object { $_ -like 'Microsoft.NETCore.App 8.*' })
if ($Mode -eq 'vm') {
    . "$PSScriptRoot\HyperV.ps1"
    Initialize-Guest
}
$failed = $total = 0
try {
    foreach ($w in Get-Targets $Writer) {
        foreach ($r in Get-Targets $Reader) {
            for ($i=0; $i -lt $Iterations; $i++) {
                foreach ($spec in $cases) {
                    $id = [guid]::NewGuid().ToString('N')
                    $folder = "$root\$id"
                    $null = New-Item -ItemType Directory -Path $folder
                    $parts = $spec.Split(':')
                    $item = [ordered]@{
                        Id=$id; Directory=$folder; Mode=$Mode; Writer=$w; Reader=$r; Versions=$versions
                        Seed=$Seed+$i; Iteration=$i+1; Checkpoint=$spec; Point=$parts[0]; Hit=1
                        Restore=''; RestoreHit=1; Retries=0; Fault=''; Decision=''; Expected=''; Result='incomplete'
                        Open='explicit'; Delay=[Random]::new($Seed+$i).Next(0,45)
                        Replay="RunDurabilityTests.cmd -Mode $Mode -Writer $w -Reader $r -Checkpoint $spec -Seed $($Seed+$i)"
                    }
                    if ($parts.Length -eq 2) { $item.Hit = [int]$parts[1] }
                    if ($spec.StartsWith('restore/')) { $item.Point='decision'; $item.Restore=$spec.Substring(8) }
                    if ($spec.StartsWith('finish/')) { $item.Point='Committed.flushed'; $item.Restore=$spec.Substring(7) }
                    if ($spec.StartsWith('fault/')) { $item.Point='decision'; $item.Fault=$spec.Substring(6) }
                    if ($Recovery -eq 'auto' -or ($Recovery -eq 'alternate' -and !$item.Fault -and ($total % 2 -eq 1))) { $item.Open='auto' }
                    $item.Replay += " -Recovery $($item.Open)"
                    if ($Mode -eq 'vm') { $item.Guest = "$guestRoot\$id"; $item.VMId = "$VMId" }
                    $total++
                    $stage = 'init'
                    try {
                        $item.Baseline = @(Invoke-Phase $item init)
                        if ($item.Baseline.Count -ne 3) { throw 'Unexpected baseline inventory' }
                        $item | ConvertTo-Json | Set-Content -LiteralPath "$folder\case.json"
                        $stage = 'write'
                        Invoke-Phase $item write
                        if ($item.Restore) {
                            $stage = 'restore'
                            if ($spec.StartsWith('finish/')) {
                                $item.Restore = 'cleanup'
                                Invoke-Phase $item restore
                                $item.Retries++
                                $item.Restore = $spec.Substring(7)
                            }
                            $times = if ($item.Restore -eq 'recover') { 3 } else { 1 }
                            for ($n=1; $n -le $times; $n++) {
                                $item.RestoreHit=$n
                                Invoke-Phase $item restore
                                $item.Retries++
                            }
                        }
                        $stage = 'inspect'
                        $item.Decision = Invoke-Phase $item inspect
                        $item.Expected = Get-Expected $item
                        $item | ConvertTo-Json | Set-Content -LiteralPath "$folder\case.json"
                        $stage = 'verify'
                        $timer = [Diagnostics.Stopwatch]::StartNew()
                        Invoke-Phase $item verify
                        $item.VerificationMs = $timer.ElapsedMilliseconds
                        $item.Result = if ($item.Expected -eq 'blocked') { 'blocked' } else { 'recovered' }
                        if (!$Keep -and $Mode -ne 'vm') {
                            $stage='cleanup'
                            $resolved = (Resolve-Path -LiteralPath $folder).Path
                            if ($resolved -ne "$root\$id" -or (Get-Item -LiteralPath $resolved).Attributes -band [IO.FileAttributes]::ReparsePoint) { throw 'Unexpected output path' }
                            Remove-Item -LiteralPath $resolved -Recurse -Force
                        }
                    } catch {
                        $failed++
                        $item.Error = "$stage $($_.Exception.Message)"
                        $item.Result = if ($item.Error -match 'Timeout|Missed|Unexpected worker|VM remained') { 'infrastructure' }
                            elseif ($stage -eq 'verify' -and $item.Error -match 'InvalidDataException|Invalid memo|Invalid record|Invalid DBF|changed files|original bytes') { 'integrity-failure' }
                            elseif ($stage -in 'inspect','verify') { 'recovery-failure' } else { 'infrastructure' }
                        Write-Warning "$id $($item.Error)"
                    }
                    $item | ConvertTo-Json -Compress | Add-Content -LiteralPath $report -Encoding UTF8
                    Write-Host "$w -> $r $spec $($item.Decision) $($item.Result)"
                    if ($Mode -eq 'vm' -and $item.Result -eq 'infrastructure') { throw 'Guest session interrupted. See report.' }
                }
            }
        }
    }
} finally {
    if ($Mode -eq 'vm' -and $guestSession) { Remove-PSSession $guestSession }
    Write-Host "$total cases, $failed failures. $report"
}
if ($failed) { exit 1 }

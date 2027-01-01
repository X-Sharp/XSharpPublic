param($Case, [string]$Action, [switch]$Guest)
$ErrorActionPreference = 'Stop'
. "$PSScriptRoot\Inspect.ps1"
$data = Join-Path $Case.Directory 'data'
$owner = "$data\first_rows.dbf"
$log = "$owner.xs-pending"

function Invoke-Worker([string]$role, [string]$point, [int]$hit = 1, [switch]$Interrupt) {
    $target = if ($role -in 'init','write') { $Case.Writer } else { $Case.Reader }
    $base = "$PSScriptRoot\bin\Release\$target\FoxEmbeddedSql.Durability"
    $info = [Diagnostics.ProcessStartInfo]::new()
    $info.WorkingDirectory = $data
    $info.UseShellExecute = $false
    $info.CreateNoWindow = $true
    $info.RedirectStandardOutput = $info.RedirectStandardError = $true
    $info.Arguments = "$role $($Case.Seed) $point $hit"
    if ($target -eq 'net47') { $info.FileName = "$base.exe" }
    else {
        $info.FileName = 'dotnet'
        $info.Arguments = '"' + $base + '.dll" ' + $info.Arguments
    }
    $process = [Diagnostics.Process]::Start($info)
    try {
        $errors = $process.StandardError.ReadToEndAsync()
        if ($Interrupt) {
            $line = $process.StandardOutput.ReadLineAsync()
            if (!$line.Wait(45000)) { throw "Timeout waiting for $role $point" }
            if ($line.Result -cne "READY $point" -or $process.HasExited) {
                if ($process.HasExited) { throw "Missed $role $point/$hit. $($errors.Result)" }
                throw "Unexpected worker signal $($line.Result)"
            }
            if ($Guest) {
                Write-Output "ARMED $point"
                if (!$process.WaitForExit(120000)) { throw 'VM remained online' }
                throw 'Worker exited before power cut'
            }
            if ($point -eq 'random') { Start-Sleep -Milliseconds $Case.Delay }
            $process.Kill()
        }
        $output = $process.StandardOutput.ReadToEndAsync()
        if (!$process.WaitForExit(45000)) { throw "Timeout in $role" }
        if (!$Interrupt -and $process.ExitCode -ne 0) { throw "$role failed. $($errors.Result) $($output.Result)" }
        if ($Interrupt -and !$process.ExitCode) { throw 'Worker ended normally' }
    } finally {
        if (!$process.HasExited) { $process.Kill(); $null = $process.WaitForExit(5000) }
        $process.Dispose()
    }
}

function Test-Blocked([string]$reason) {
    $before = Get-Snapshot $data
    Invoke-Worker blocked $reason
    if (Compare-Object $before (Get-Snapshot $data)) { throw 'Blocked recovery changed files' }
}

function Test-Fault([string]$fault) {
    $marker = "$data\peer\second_rows.dbf.xs-pending"
    $peer = "$data\peer\second_rows.dbf"
    $held = "$data\saved"
    switch ($fault) {
        'lock' {
            $lock = [IO.File]::Open($peer,'Open','Read','Read')
            try { Test-Blocked io } finally { $lock.Dispose() }
        }
        'missing' {
            [IO.File]::Move($peer,$held)
            try { Test-Blocked io } finally { [IO.File]::Move($held,$peer) }
        }
        'directory' {
            [IO.Directory]::Move("$data\peer",$held)
            try { Test-Blocked io } finally { [IO.Directory]::Move($held,"$data\peer") }
        }
        'replace' {
            [IO.File]::Move($peer,$held)
            [IO.File]::Copy($held,$peer)
            try { Test-Blocked invalid } finally {
                [IO.File]::Move($peer,"$($Case.Directory)\replacement.bin")
                [IO.File]::Move($held,$peer)
            }
        }
        default {
            $path = if ($fault -eq 'locator') { $marker } else { $log }
            $original = [IO.File]::ReadAllBytes($path)
            $bad = $original.Clone()
            switch ($fault) {
                'truncate' { $bad = [byte[]]$bad[0..12287] }
                'locator' {
                    $bad[28] = $bad[28] -bxor 1
                    $sha = [Security.Cryptography.SHA256]::Create()
                    try { $sha.ComputeHash($bad,0,$bad.Length-32).CopyTo($bad,$bad.Length-32) } finally { $sha.Dispose() }
                }
                'conflict' {
                    $bad[64] = 2
                    $sha = [Security.Cryptography.SHA256]::Create()
                    try { $sha.ComputeHash($bad,0,100).CopyTo($bad,100) } finally { $sha.Dispose() }
                }
                'checksum' { $bad[12295] = $bad[12295] -bxor 1 }
                default { throw "Unknown fault $fault" }
            }
            [IO.File]::WriteAllBytes($path,$bad)
            try { Test-Blocked invalid } finally { [IO.File]::WriteAllBytes($path,$original) }
        }
    }
}

switch ($Action) {
    init {
        $drive = [IO.DriveInfo]::new([IO.Path]::GetPathRoot($data))
        if ($drive.DriveType -ne 'Fixed' -or $drive.DriveFormat -ne 'NTFS') { throw 'Requires local fixed NTFS' }
        $null = New-Item -ItemType Directory -Path "$data\peer"
        Invoke-Worker init none
        # Establish the on-disk baseline before arming any interruption.
        foreach ($file in Get-ChildItem -LiteralPath $data -File -Recurse) {
            $stream = [IO.File]::Open($file.FullName,'Open','ReadWrite','None')
            try { $stream.Flush($true) } finally { $stream.Dispose() }
        }
        Test-Physical $data old
        Get-Snapshot $data | Where-Object { $_ -notmatch '\.fpt=' }
    }
    write { Invoke-Worker write $Case.Point $Case.Hit -Interrupt }
    restore { Invoke-Worker restore $Case.Restore $Case.RestoreHit -Interrupt }
    inspect {
        $decision = Read-Decision $data
        $backup = "$($Case.Directory)\before"
        if (!(Test-Path -LiteralPath $backup)) { Copy-Item -LiteralPath $data -Destination $backup -Recurse }
        $decision
    }
    verify {
        if ($Case.Expected -eq 'blocked') { Test-Blocked invalid; return }
        if ($Case.Fault) { Test-Fault $Case.Fault }
        Invoke-Worker $Case.Open $Case.Expected
        Test-Physical $data $Case.Expected
        if ($Case.Expected -eq 'old' -and (Compare-Object $Case.Baseline (Get-Snapshot $data | Where-Object { $_ -notmatch '\.fpt=' }))) {
            throw 'Rollback did not restore original bytes'
        }
        if ($Case.Mode -ne 'verify') { Invoke-Worker reuse $Case.Expected }
    }
}

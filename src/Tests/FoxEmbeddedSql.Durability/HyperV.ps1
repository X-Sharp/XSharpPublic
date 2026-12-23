# Host only. A matching VM ID, host opt-in and guest opt-in are all required.
function Get-LabVM {
    $vm = Get-VM -Id $VMId -ErrorAction Stop
    if ($vm.Notes -cne 'DBFVFP disposable durability guest' -or
        $vm.AutomaticCheckpointsEnabled -or $vm.State -ne 'Running') {
        throw 'Requires a running, explicitly marked disposable VM with automatic checkpoints off.'
    }
    return $vm
}

function Connect-LabGuest {
    $timer = [Diagnostics.Stopwatch]::StartNew()
    do {
        try {
            $connection = New-PSSession -VMId $VMId -Credential $Credential -ErrorAction Stop
            break
        } catch {
            if ($timer.Elapsed.TotalSeconds -gt 180) { throw }
            Start-Sleep -Seconds 2
        }
    } while ($true)
    $script:guestSession = $connection
    Invoke-Command -Session $connection -ArgumentList "$VMId" -ScriptBlock {
        param($id)
        $ErrorActionPreference = 'Stop'
        $marker = Get-Item -LiteralPath 'C:\DBFVFP-disposable.txt'
        if ((Get-Content $marker.FullName -Raw).Trim() -ne $id) { throw 'Guest identity mismatch' }
        if (!(dotnet --list-runtimes | Select-String '^Microsoft.NETCore.App 8\.')) { throw 'Guest requires .NET 8' }
    }
}

function Initialize-Guest {
    if (!$VMId -or !$Credential) { throw 'Supply VMId and Credential from PowerShell' }
    $null = Get-LabVM
    $script:guestRoot = "C:\DBFVFP-$sessionId"
    Connect-LabGuest
    Invoke-Command -Session $guestSession -ArgumentList $guestRoot -ScriptBlock {
        param($path)
        $null = New-Item -ItemType Directory -Path "$path\bin\Release" -ErrorAction Stop
    }
    foreach ($file in 'Inspect.ps1','Phase.ps1') {
        Copy-Item -LiteralPath "$PSScriptRoot\$file" -Destination $guestRoot -ToSession $guestSession
    }
    foreach ($target in $targets) {
        Copy-Item -LiteralPath "$PSScriptRoot\bin\Release\$target" -Destination "$guestRoot\bin\Release" -ToSession $guestSession -Recurse
    }
}

function Invoke-GuestPhase($item,[string]$action) {
    $command = {
        param($path,$test,$phase)
        $ErrorActionPreference = 'Stop'
        $test.Directory = "$path\$($test.Id)"
        & "$path\Phase.ps1" $test $phase -Guest
    }
    $arguments = @($guestRoot,$item,$action)
    if ($action -notin 'write','restore') {
        Invoke-Command -Session $guestSession -ScriptBlock $command -ArgumentList $arguments
        return
    }

    $expected = if ($action -eq 'write') { $item.Point } else { $item.Restore }
    $job = Invoke-Command -Session $guestSession -ScriptBlock $command -ArgumentList $arguments -AsJob
    try {
        $deadline = [Diagnostics.Stopwatch]::StartNew()
        do {
            if ($job.State -ne 'Running' -or $deadline.Elapsed.TotalSeconds -gt 60) { throw "No guest acknowledgement for $expected" }
            $signal = Receive-Job -Job $job
            if ($signal) { break }
            Start-Sleep -Milliseconds 50
        } while ($true)
        if ($signal -isnot [string] -or $signal -cne "ARMED $expected") { throw 'Unexpected guest signal' }
        $vm = Get-LabVM
        Stop-VM -VM $vm -TurnOff -Force -Confirm:$false
        if ((Get-VM -Id $VMId).State -ne 'Off') { throw 'Power interruption not confirmed' }
    } finally {
        Remove-Job -Job $job -Force -ErrorAction SilentlyContinue
        Remove-PSSession $guestSession -ErrorAction SilentlyContinue
    }
    Get-VM -Id $VMId | Start-VM | Out-Null
    Connect-LabGuest
}

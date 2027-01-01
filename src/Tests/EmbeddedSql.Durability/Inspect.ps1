# Read the DML control copies independently before DBFVFP opens any file.
function Read-Decision([string]$data) {
    $log = Join-Path $data 'first_rows.dbf.xs-pending'
    if (!(Test-Path -LiteralPath $log)) { return 'absent' }
    $bytes = [IO.File]::ReadAllBytes($log)
    $sha = [Security.Cryptography.SHA256]::Create()
    try {
        $copies = foreach ($offset in 0,4096,8192) {
            if ($bytes.Length -lt $offset+132) { continue }
            $length = [BitConverter]::ToInt32($bytes,$offset+4)
            if ($length -ne 100) { continue }
            $hash = [BitConverter]::ToString($sha.ComputeHash($bytes,$offset,$length))
            if ($hash -cne [BitConverter]::ToString($bytes,$offset+100,32)) { continue }
            if ([Text.Encoding]::ASCII.GetString($bytes,$offset,4) -cne 'XSJC' -or
                [BitConverter]::ToInt32($bytes,$offset+8) -ne 1 -or
                [BitConverter]::ToInt32($bytes,$offset+24) -ne 1) { return 'invalid' }
            [pscustomobject]@{
                Identity = [BitConverter]::ToString($bytes,$offset,44)
                Generation = [BitConverter]::ToInt64($bytes,$offset+44)
                Phase = [BitConverter]::ToInt32($bytes,$offset+64)
                Hash = $hash
            }
        }
        if (!$copies -or @($copies.Identity | Select-Object -Unique).Count -ne 1) { return 'invalid' }
        $latest = ($copies | Measure-Object Generation -Maximum).Maximum
        $matchesAtLatest = @($copies | Where-Object Generation -eq $latest)
        if ($matchesAtLatest.Count -lt 2 -or @($matchesAtLatest.Hash | Select-Object -Unique).Count -ne 1) { return 'ambiguous' }
        switch ($matchesAtLatest[0].Phase) {
            0 { 'preparing' }
            1 { 'publishing' }
            2 { 'committed' }
            3 { 'restored' }
            default { 'invalid' }
        }
    } finally { $sha.Dispose() }
}

function Get-Snapshot([string]$data) {
    foreach ($file in Get-ChildItem -LiteralPath $data -File -Recurse | Sort-Object FullName) {
        $file.FullName.Substring($data.Length) + '=' + (Get-FileHash -LiteralPath $file.FullName).Hash
    }
}

function Test-Physical([string]$data, [string]$state) {
    $count = if ($state -eq 'new') { 2 } else { 1 }
    $memo = [IO.File]::ReadAllBytes("$data\first_rows.fpt")
    $blockSize = 256 * [int]$memo[6] + $memo[7]
    if (!$blockSize) { throw 'Invalid FPT block size' }
    foreach ($name in 'first_rows','peer\second_rows') {
        $bytes = [IO.File]::ReadAllBytes("$data\$name.dbf")
        $header = [BitConverter]::ToUInt16($bytes,8)
        $width = [BitConverter]::ToUInt16($bytes,10)
        $end = $header + $width*$count
        $first = $name -eq 'first_rows'
        if ([BitConverter]::ToInt32($bytes,4) -ne $count -or $width -ne (5 + 4*[int]$first) -or
            $header -lt 33 -or $bytes.Length -ne $end+1 -or $bytes[$end] -ne 26) { throw "Invalid DBF layout $name" }
        for ($row=0; $row -lt $count; $row++) {
            $offset = $header + $row*$width
            $flag = if ($row -and !$first) { 42 } else { 32 }
            $key = if ($row) { 3 } else { $count }
            if ($bytes[$offset] -ne $flag -or [BitConverter]::ToInt32($bytes,$offset+1) -ne $key) { throw "Invalid record $name/$row" }
            if ($first) {
                $pointer = [long][BitConverter]::ToUInt32($bytes,$offset+5) * $blockSize
                if ($pointer -lt 512 -or $pointer+8 -gt $memo.Length) { throw "Invalid memo pointer $pointer" }
                $size = [Net.IPAddress]::NetworkToHostOrder([BitConverter]::ToInt32($memo,$pointer+4))
                if ($size -le 0 -or $pointer+8+$size -gt $memo.Length) { throw 'Invalid memo length' }
            }
        }
    }
}

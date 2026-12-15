param([ValidateSet("net47","net8.0")][string]$Target, [string]$Output)
$ErrorActionPreference = 'Stop'
if (!$Output -or !$Target) { throw 'Specify Target and a new Output directory.' }
$worker = Join-Path $PSScriptRoot "..\..\Tests\FoxEmbeddedSql.TransactionWorker\bin\Release\$Target\FoxEmbeddedSql.TransactionWorker"
$root = (New-Item -ItemType Directory -Path $Output).FullName
foreach ($role in 'preparation','dml','ddl') {
    $directory = (New-Item -ItemType Directory -Path (Join-Path $root $role)).FullName
    if ($Target -eq 'net47') { & "$worker.exe" "fixture-$role" $directory unused }
    else { & dotnet "$worker.dll" "fixture-$role" $directory unused }
    if ($LASTEXITCODE -ne 73) { throw "Failed to interrupt $role on $Target" }
    $files = Get-ChildItem -LiteralPath $directory -File
    foreach ($file in $files) {
        $hash = (Get-FileHash -LiteralPath $file.FullName).Hash
        Rename-Item -LiteralPath $file.FullName -NewName ($file.Name + ".bin")
        "$hash $role/$($file.Name).bin" | Add-Content -Path "$root\SHA256.txt" -Encoding ASCII
    }
}
$version = [System.Reflection.AssemblyName]::GetAssemblyName((Join-Path (Split-Path $worker) 'XSharp.Core.dll')).Version
"Target $Target, XSharp.Core $version. Preparation 1.0 cleanup, DML 1.0 rollback to ID 1, DDL 1.1 rollback to absent." | Set-Content -Path "$root\origin.txt" -Encoding ASCII

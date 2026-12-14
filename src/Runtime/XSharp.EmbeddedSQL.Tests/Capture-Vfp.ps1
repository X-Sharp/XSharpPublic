# Run explicitly on a Windows machine with VFP 9. Normal tests only read the fixture.
[CmdletBinding()]
param([string]$OutputPath, [switch]$Dml)
if (!$OutputPath) {
    $OutputPath = Join-Path $PSScriptRoot $(if ($Dml) { 'Vfp9Dml.tsv' } else { 'Vfp9.tsv' })
}
$ErrorActionPreference = 'Stop'
$queries = @(
    'select sum(cashval+cashval) as val from samples'
    'select avg(cashval+cashval) as val from samples'
    'select sum(cashval*id) as val from samples'
    'select sum(id+id) as val from samples'
    'select avg(id+id) as val from samples'
    'select sum(amount*id) as val from samples'
    'select sum(amount+amount) as val from samples'
    'select sum(1) as val from samples'
    'select avg(1) as val from samples'
    'select sum(amt) as val from precisionrows'
    'select avg(amt) as val from precisionrows'
    'select avg(price) as val from precisionrows where id<3'
    'select avg(price) as val from precisionrows where id>3'
    'select avg(id)+0.0 as val from precisionrows where id<3'
    'select avg(id) as val from precisionrows where id<3'
    'select sum(price) as val from precisionrows'
    'select avg(distinct price) as val from precisionrows'
    'select round(amount,0) as val from samples order by id'
    'select round(amount,2) as val from samples order by id'
    'select sum(amount+id) as val from samples'
    'select avg(amount+id) as val from samples'
    'select id from samples where txt = "AB" order by id'
    'select id from samples where txt == "AB" order by id'
    'select id from samples where txt = "ab" order by id'
    'select id from samples where txt = chr(233) order by id'
    'select id from samples where txt > "AB" order by id'
    'select distinct txt from samples order by txt'
    'select count(*) as val from samples group by txt order by val'
    'select a.id as val from samples a join samples b on a.txt=b.txt order by val'
    'select round(amount,1) as val from samples order by id'
    'select amount+id as val from samples order by id'
    'select cashval+cashval as val from samples order by id'
    'select cast(amount as i) as val from samples order by id'
    'select cast(amount as i not null) as val from samples order by id'
    'select id from samples where amount is null'
    'select avg(id) as val from samples where id<3'
    'select sum(distinct amount) as val from samples'
    'select 1/0 as val from samples where id=1'
    'select cast(2147483648 as i) as val from samples where id=1'
    'select cast(amount as b(4)) as val from samples order by id'
    'select cast(amount as f(10,2)) as val from samples order by id'
    'select sum(amount) as val from samples group by txt having count(*)>1'
    'select avg(amount) as val from samples where id>3'
    'select sum(whole) as val from samples'
    'select avg(whole) as val from samples where id<3'
    'select sum(realval) as val from samples'
    'select avg(realval) as val from samples'
    'select avg(dblval) as val from samples'
    'select sum(dblval) as val from samples'
    'select id from samples where txt <> "ABC" order by id'
    'select id from samples where txt <= "AB" order by id'
)
foreach ($expr in 'sum(amount)','avg(amount)','sum(cashval)','avg(cashval)','min(amount)','max(amount)','count(amount)','count(*)','sum(id)','avg(id)') {
    foreach ($filter in '', ' where id<0', ' where amount is null') {
        $queries += "select $expr as val from samples$filter"
    }
}
$program = @"
LPARAMETERS tcOutput
TRY
SET TALK OFF
SET SAFETY OFF
SET DELETED ON
SET EXACT OFF
SET ENGINEBEHAVIOR 90
SET COLLATE TO "MACHINE"
CREATE CURSOR precisionrows (id I, amt N(20,4), price Y)
INSERT INTO precisionrows VALUES (1,90000000000000.0000,1.0000)
INSERT INTO precisionrows VALUES (2,0.0010,1.0001)
INSERT INTO precisionrows VALUES (3,-90000000000000.0000,0)
INSERT INTO precisionrows VALUES (4,0,-1.0000)
INSERT INTO precisionrows VALUES (5,0,-1.0001)
CREATE CURSOR samples (id I, txt C(4), amount N(10,2) NULL, cashval Y NULL, whole N(6), realval F(10,2), dblval B(4))
INSERT INTO samples VALUES (1,"AB",1.25,1.2345,1,1.25,1.125)
INSERT INTO samples VALUES (2,"ABC",-1.25,-1.2345,2,2.25,2.125)
INSERT INTO samples VALUES (3,"ab",.NULL.,.NULL.,3,3.25,3.125)
INSERT INTO samples VALUES (4,"AB ",2.55,0.0001,4,4.25,4.125)
INSERT INTO samples VALUES (5,CHR(233),0.01,0.0002,5,5.25,5.125)
=STRTOFILE("v2 "+VERSION()+" CP"+TRANSFORM(CPCURRENT())+" ENGINE90 EXACT OFF"+CHR(13)+CHR(10),tcOutput)
CATCH TO problem
=STRTOFILE(problem.Message+STR(problem.LineNo),tcOutput+".err")
RETURN
ENDTRY
LOCAL ARRAY meta[1]
LOCAL stmt, resultText, valueType, cell, caught, tallyValue
"@
foreach ($mode in 'OFF','ON','GENERAL') {
    $ansi = if ($mode -eq 'ON') {'ON'} else {'OFF'}
    $collation = if ($mode -eq 'GENERAL') {'GENERAL'} else {'MACHINE'}
    foreach ($query in $queries) {
        if ($mode -ne 'OFF' -and !$query.Contains('txt')) {continue}
        $program += @"

SET COLLATE TO "$collation"
SET ANSI $ansi
SELECT samples
GO TOP
stmt = '$query into cursor actual readwrite'
TRY
    &stmt
    tallyValue = _TALLY
    =AFIELDS(meta)
    resultText = TRANSFORM(tallyValue)+"|"+meta[1,2]+":"+TRANSFORM(meta[1,3])+":"+TRANSFORM(meta[1,4])
    SCAN
        cell = EVALUATE(FIELD(1))
        valueType = VARTYPE(cell)
        DO CASE
        CASE ISNULL(cell)
            resultText = resultText+"|NULL"
        CASE valueType = "C"
            resultText = resultText+"|"+STRCONV(cell,15)
        OTHERWISE
            resultText = resultText+"|"+ALLTRIM(STR(cell,30,12))
        ENDCASE
    ENDSCAN
CATCH TO caught
    resultText = "ERR"+TRANSFORM(caught.ErrorNo)
ENDTRY
IF USED("actual")
    USE IN actual
ENDIF
=STRTOFILE("$mode"+CHR(9)+stmt+CHR(9)+resultText+CHR(13)+CHR(10),tcOutput,1)

"@
    }
}
$program += "USE IN samples"
$expected = 1+$queries.Count+2*@($queries | Where-Object { $_.Contains('txt') }).Count
if ($Dml) {
    $program = Get-Content -Raw (Join-Path $PSScriptRoot 'Capture-Dml.vfp')
    $expected = 25
}
$dir = Join-Path ([IO.Path]::GetTempPath()) ([guid]::NewGuid().ToString('N'))
[IO.Directory]::CreateDirectory($dir) | Out-Null
$source = Join-Path $dir 'capture.prg'
$report = Join-Path $dir 'report.tsv'
try {
    [IO.File]::WriteAllText($source, ($program -replace '\r?\n', "`r`n"), [Text.Encoding]::ASCII)
    $vfp = New-Object -ComObject VisualFoxPro.Application.9
    $vfp.Visible = $false
    if ($vfp.Eval("CPCURRENT()") -ne 1252) {throw "The reference data requires code page 1252."}
    $vfp.DoCmd('ON ERROR =STRTOFILE(MESSAGE()+STR(LINENO()),"'+$report+'.err")')
    $vfp.DoCmd('SET TALK OFF')
    $vfp.DoCmd('COMPILE "' + $source + '"')
    if (Test-Path "$dir/capture.err") {Get-Content "$dir/capture.err" -First 12; throw 'Compile failed'}
    try { $vfp.DoCmd('DO "' + $source + '" WITH "' + $report + '"') } catch {
        Get-ChildItem -LiteralPath $dir -Filter *.err | ForEach-Object {Get-Content -LiteralPath $_.FullName -First 10}
        throw
    }
    if (Test-Path "$report.err") {throw [IO.File]::ReadAllText("$report.err")}
    $lines = [IO.File]::ReadAllLines($report)
    if ($lines.Count -ne $expected) {throw 'Incomplete VFP reference'}
    [IO.File]::WriteAllLines($OutputPath,$lines,[Text.Encoding]::ASCII)
} finally {
    if ($vfp) {
        try {$vfp.DoCmd('QUIT')} catch {} finally {[void][Runtime.InteropServices.Marshal]::FinalReleaseComObject($vfp)}
    }
    foreach ($name in 'capture.prg','capture.fxp','capture.err','report.tsv','report.tsv.err') {
        [IO.File]::Delete((Join-Path $dir $name))
    }
    [IO.Directory]::Delete($dir)
}

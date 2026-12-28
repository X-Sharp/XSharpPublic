// 998. FoxPro CALCULATE: SUM, AVG, CNT, MAX, MIN, STD, VAR and NPV, with FOR, WHILE, NEXT, TO ARRAY and IN.
// Expected values from VFP 9.
#pragma warnings(9073, off)
#pragma options("allowdot", enable)
#pragma options("lb", enable)
#pragma options("memvar", enable)
#pragma options("undeclared", enable)
#pragma options("vo15", enable)
#pragma options("allowoldstyleassignments", enable)

FUNCTION Start() AS VOID
    LOCAL nSum, nAvg, nCnt, nMax, nMin, nStd, nVar, dMax, cMax, cMin, ySum, yAvg, nNpv, uNull
    LOCAL cAlias := "C998"
    RddSetDefault("DBFVFP")
    DbCreate("C998", {{"N","N",10,2},{"D","D",8,0},{"C","C",5,0},{"Y","Y",8,4}})
    USE C998 EXCLUSIVE
    APPEND BLANK
    REPLACE N WITH 10, D WITH 2024.01.05, C WITH "bb", Y WITH $1.5
    APPEND BLANK
    REPLACE N WITH 20, D WITH 2024.03.01, C WITH "aa", Y WITH $2.5
    APPEND BLANK
    REPLACE N WITH 40, D WITH 2023.12.31, C WITH "cc", Y WITH $3

    CALCULATE SUM(n), AVG(n), CNT(), Max(n), Min(n), STD(n), VAR(n) TO nSum, nAvg, nCnt, nMax, nMin, nStd, nVar
    xAssert( nSum == 70 .AND. nCnt == 3 .AND. nMax == 40 .AND. nMin == 10 )
    xAssert( Abs(nAvg - 23.3333333333) < 0.000001 )
    xAssert( Abs(nStd - 12.4721912892) < 0.000001 .AND. Abs(nVar - 155.5555555556) < 0.000001 )
    xAssert( _TALLY == 3 .AND. EOF() )

    CALCULATE Max(d), Max(c), Min(c), SUM(y), AVG(y) TO dMax, cMax, cMin, ySum, yAvg
    xAssert( dMax == 2024.03.01 .AND. AllTrim(cMax) == "cc" .AND. AllTrim(cMin) == "aa" )
    xAssert( ValType(ySum) == "Y" .AND. ySum == $7 .AND. ValType(yAvg) == "Y" )

    // empty scope: blank value of the type, _TALLY 0
    CALCULATE SUM(n), AVG(n), CNT(), Max(d), SUM(y) FOR n > 100 TO nSum, nAvg, nCnt, dMax, ySum
    xAssert( nSum == 0 .AND. nAvg == 0 .AND. nCnt == 0 .AND. _TALLY == 0 )
    xAssert( ValType(dMax) == "D" .AND. Empty(dMax) .AND. ValType(ySum) == "Y" )

    CALCULATE NPV(0.1, n), NPV(0.1, n, -50) TO nNpv, nSum
    xAssert( Abs(nNpv - 55.6724267468) < 0.000001 .AND. Abs(nSum - 5.6724267468) < 0.000001 )

    // scope: NEXT stops on the last record processed, WHILE on the first record that fails
    GO TOP
    CALCULATE SUM(n) NEXT 2 TO nSum
    xAssert( nSum == 30 .AND. RecNo() == 2 )
    GO TOP
    CALCULATE CNT() WHILE n < 30 TO nCnt
    xAssert( nCnt == 2 .AND. RecNo() == 3 .AND. _TALLY == 2 )

    // NULL values are ignored, CNT() counts the records; MAX() of NULL values only is .NULL.
    CALCULATE SUM(IIF(n > 15, .NULL., n)), AVG(IIF(n > 15, .NULL., n)), Max(IIF(n > 0, .NULL., n)), CNT() TO nSum, nAvg, uNull, nCnt
    xAssert( nSum == 10 .AND. nAvg == 10 .AND. IsNull(uNull) .AND. nCnt == 3 )

    // TO ARRAY: the array is enlarged when needed, other elements are kept
    LOCAL ARRAY aSmall[1]
    CALCULATE SUM(n), CNT() TO ARRAY aSmall
    xAssert( ALen(aSmall) == 2 .AND. aSmall[1] == 70 .AND. aSmall[2] == 3 )
    DIMENSION aLarge[5]
    STORE "x" TO ARRAY aLarge
    CALCULATE SUM(n), CNT() TO ARRAY aLarge FOR n > 10
    xAssert( ALen(aLarge) == 5 .AND. aLarge[1] == 60 .AND. aLarge[2] == 2 .AND. aLarge[3] == "x" )

    // IN: the selected work area does not change
    SELECT 0
    LOCAL nArea := Select()
    CALCULATE SUM(n) TO nSum IN (cAlias)
    xAssert( nSum == 70 .AND. Select() == nArea )
    CALCULATE CNT() TO nCnt IN C998
    xAssert( nCnt == 3 .AND. Select() == nArea )
    // clause order, lower case
    calculate sum(n) to nSum for n < 30 in c998
    xAssert( nSum == 30 )

    USE IN C998
    FErase("C998.dbf")

PROC xAssert( l AS LOGIC ) AS VOID
    IF .NOT. l
        THROW Exception{ "Incorrect result in line " + System.Diagnostics.StackTrace{ TRUE }:GetFrame( 1 ):GetFileLineNumber():ToString() }
    ENDIF
    ? "Assertion passed"

USING System
USING Xunit
USING XSharp

// Make accidental host binding observable, including in an optimized index bound.
FUNCTION DTOT(dayValue AS DATE) AS System.DateTime
    RETURN ((System.DateTime)dayValue):AddDays(1)

FUNCTION ScalarOffset(value AS INT) AS INT
    RETURN value + 7

BEGIN NAMESPACE XSharp.EmbeddedSql.DialectTests

STATIC FUNCTION CreateScalarRows() AS VOID
    CREATE CURSOR scalar_src (id I, qty I NULL, dayval D NULL, stamp T NULL, opt C(3) NULL)
    VAR sourceStamp := System.DateTime{2024, 2, 29, 12, 34, 56}
    INSERT INTO scalar_src VALUES (1, NIL, NIL, NIL, "AB")
    INSERT INTO scalar_src VALUES (2, 25, SToD("20240229"), sourceStamp, NIL)
    INSERT INTO scalar_src VALUES (3, 0, SToD(""), System.DateTime.MinValue, "")
    RETURN

FUNCTION CheckScalarProjections() AS VOID
    CreateScalarRows()
    SELECT IIF(ISNULL(qty), 0, qty) AS amount, ISNULL(UPPER(opt)) AS missing ;
        FROM scalar_src ORDER BY id INTO CURSOR scalar_branches
    Assert.Equal(0, (INT)FieldGet(1))
    Assert.False((LOGIC)FieldGet(2))
    DbSkip()
    Assert.Equal(25, (INT)FieldGet(1))
    Assert.True((LOGIC)FieldGet(2))
    DbCloseArea()
    DbSelectArea("scalar_src")
    // The FoxPro Currency overload must not change shared runtime calls.
    VAR amount := (CURRENCY)(-2.25m)
    Assert.Equal(-3, (INT)Eval(MCompile("{|x| FLOOR(x)}"), amount))
    // Host dialects retain X# DateTime offsets in days.
    SELECT stamp + 1 AS tomorrow FROM scalar_src WHERE id = 2 INTO CURSOR scalar_time
    Assert.Equal(System.DateTime{2024, 3, 1, 12, 34, 56}, (System.DateTime)FieldGet(1))
    DbCloseArea()
    CREATE CURSOR scalar_fp (dbl B(6), flt F(12,6))
    INSERT INTO scalar_fp VALUES (1.234567, 1.234567)
    SELECT dbl+0 AS dbval, flt+0 AS flval FROM scalar_fp INTO CURSOR scalar_scale
    VAR fpFields := DbStruct()
    FOR VAR pos := 1 TO 2
        Assert.Equal(20, (INT)fpFields[pos,3])
        Assert.Equal(4, (INT)fpFields[pos,4])
        Assert.Equal((REAL8)1.2346, (REAL8)FieldGet(pos), 6)
    NEXT
    DbCloseArea()
    DbCloseArea("scalar_fp")
    DbSelectArea("scalar_src")
    SELECT -5%2 AS negmod, MOD(-5,2) AS fnmod, 5%(-2) AS posmod FROM scalar_src WHERE id = 2 INTO CURSOR scalar_mod
    Assert.Equal(-1, (INT)FieldGet(1))
    Assert.Equal(-1, (INT)FieldGet(2))
    Assert.Equal(1, (INT)FieldGet(3))
    DbCloseArea()
    SELECT id^2 AS sq, id**2 AS sq2, 2.0^3 AS cube FROM scalar_src WHERE id = 2 INTO CURSOR scalar_pow
    VAR powFields := DbStruct()
    Assert.Equal(11, (INT)powFields[1,3])
    Assert.Equal(0, (INT)powFields[1,4])
    Assert.Equal(4, (INT)FieldGet(1))
    Assert.Equal(4, (INT)FieldGet(2))
    Assert.Equal(8, (INT)FieldGet(3))
    DbCloseArea()
    Assert.Equal(System.DateTime{2024, 3, 1}, DTOT(SToD("20240229")))
    SELECT id, ISNULL(UPPER(opt)) AS missing, NVL(INT(qty),99) AS amount ;
        FROM scalar_src ORDER BY id INTO CURSOR scalar_nulls
    Assert.Equal(3, RuntimeState.Tally)
    Assert.False((LOGIC)FieldGet(2))
    Assert.Equal(99, (INT)FieldGet(3))
    DbSkip()
    Assert.True((LOGIC)FieldGet(2))
    Assert.Equal(25, (INT)FieldGet(3))
    DbCloseArea()

    // Shared dialects propagate SQL NULL before calling the host string functions.
    SELECT ISNULL(LEFT(opt,1)), ISNULL(RIGHT(opt,1)), ISNULL(SPACE(qty)), ;
        ISNULL(PADL(opt,4)), ISNULL(PADR(opt,4)), ISNULL(PADC(opt,4)), ;
        ISNULL(STR(qty,3)), ISNULL(REPLICATE(opt,2)) ;
        FROM scalar_src WHERE id<=2 ORDER BY id INTO CURSOR scalar_text
    Assert.Equal(2, RuntimeState.Tally)
    FOR VAR row := 1 TO 2
        FOR VAR col := 1 TO 8
            Assert.Equal(IIF(col==3 .OR. col==7, row==1, row==2), (LOGIC)FieldGet(col))
        NEXT
        DbSkip()
    NEXT
    DbCloseArea()

    SELECT iSnUlL(qty) AS missing, INLIST(qty, .NULL., 25) AS listed, BETWEEN(qty, 1, 25) AS inrange, ;
        ROUND(qty, -1) AS rounded, dToT(dayval) AS midnight, TTOD(stamp) AS daycopy ;
        FROM scalar_src ORDER BY id INTO CURSOR scalar_values
    Assert.Equal(3, RuntimeState.Tally)
    Assert.True((LOGIC)FieldGet(1))
    FOR VAR n := 2 TO 6
        Assert.Same(DBNull.Value, RuntimeState.Workareas:CurrentWorkarea:GetValue(n))
    NEXT
    DbSkip()
    Assert.False((LOGIC)FieldGet(1))
    Assert.True((LOGIC)FieldGet(2))
    Assert.True((LOGIC)FieldGet(3))
    Assert.Equal(30, (INT)FieldGet(4))
    Assert.Equal(System.DateTime{2024, 2, 29}, (System.DateTime)FieldGet(5))
    Assert.True((DATE)FieldGet(6) == SToD("20240229"))
    DbSkip()
    Assert.Same(DBNull.Value, RuntimeState.Workareas:CurrentWorkarea:GetValue(2))
    Assert.False((LOGIC)FieldGet(3))
    Assert.True(Empty(FieldGet(5)))
    Assert.True(Empty(FieldGet(6)))

    SELECT ISNULL(qty) AS missing, INLIST(qty, 25) AS listed, BETWEEN(qty, 1, 25) AS inrange, ;
        ROUND(.NULL., 0) AS rounded, DTOT(.NULL.) AS midnight, TTOD(.NULL.) AS daycopy ;
        FROM scalar_src WHERE id < 0 INTO CURSOR scalar_empty
    Assert.Equal(0, RuntimeState.Tally)
    VAR fields := DbStruct()
    Assert.Equal("L", (STRING)fields[1, 2])
    Assert.Equal("L:0", (STRING)fields[2, 2])
    Assert.Equal("L:0", (STRING)fields[3, 2])
    Assert.Equal("N:0", (STRING)fields[4, 2])
    Assert.Equal("T:0", (STRING)fields[5, 2])
    Assert.Equal("D:0", (STRING)fields[6, 2])

    SELECT ISNULL(ROUND(id, qty)) AS nullplaces, INLIST(ISNULL(qty), .T.) AS nested, ;
        ROUND(-1.5, 0) AS negative, ScalarOffset(ROUND(id, 0)) AS customval, ;
        INLIST(id, 2,3,4,5,6,7,8,9,10,11,12,13,14,15,16,17,18,19,20,21,22,23,24,25,26,1) AS longlist ;
        FROM scalar_src WHERE id = 1 INTO CURSOR scalar_nested
    Assert.True((LOGIC)FieldGet(1))
    Assert.True((LOGIC)FieldGet(2))
    Assert.Equal(-2, (INT)FieldGet(3))
    Assert.Equal(8, (INT)FieldGet(4))
    Assert.True((LOGIC)FieldGet(5))

    // Host dialects retain dynamic mixed columns and numeric widening.
    SELECT IIF(id=1,'A',id) AS mixed, ICASE(id=1,'B',id) AS choices, ;
        IIF(id=1,1,2.50) AS amount, IIF(id=1,qty,id) AS optionalval, ;
        IIF(id>0,id,1/(id-id)) AS guarded FROM scalar_src ORDER BY id INTO CURSOR scalar_mixed
    Assert.Equal(3, RuntimeState.Tally)
    fields := DbStruct()
    Assert.Equal(2, (INT)fields[3,4])
    Assert.Equal("A", (STRING)FieldGet(1))
    Assert.Equal("B", (STRING)FieldGet(2))
    Assert.Same(DBNull.Value, RuntimeState.Workareas:CurrentWorkarea:GetValue(4))
    DbSkip()
    Assert.Equal("2", (STRING)FieldGet(1))
    Assert.Equal("2", (STRING)FieldGet(2))
    Assert.Equal((REAL8)2.5, (REAL8)FieldGet(3))
    Assert.Equal(2, (INT)FieldGet(4))
    Assert.Equal(2, (INT)FieldGet(5))
    DbCloseArea()

    SELECT nVl(opt, 'missing') AS bynull, eVl(opt, 'missing') AS byempty, ISBLANK(opt) AS blanked, ;
        VARTYPE(opt) AS actual, VARTYPE(opt, .T.) AS declared, ;
        ICASE(ISNULL(opt), 2, ISBLANK(opt), 3, 1) AS chosen, ICASE(id = 1, id) AS firstonly ;
        FROM scalar_src ORDER BY id INTO CURSOR scalar_choice
    Assert.Equal(3, RuntimeState.Tally)
    fields := DbStruct()
    FOR VAR col := 1 TO 2
        Assert.Equal("C:0", (STRING)fields[col, 2])
        Assert.Equal(3, (INT)fields[col, 3])
        Assert.Equal("AB ", (STRING)FieldGet(col))
    NEXT
    Assert.Equal(1, (INT)FieldGet(7))
    DbSkip()
    Assert.Equal("mis", (STRING)FieldGet(1))
    Assert.Same(DBNull.Value, RuntimeState.Workareas:CurrentWorkarea:GetValue(2))
    Assert.Same(DBNull.Value, RuntimeState.Workareas:CurrentWorkarea:GetValue(7))
    DbSkip()
    Assert.Equal("   ", (STRING)FieldGet(1))
    Assert.Equal("mis", (STRING)FieldGet(2))
    Assert.Same(DBNull.Value, RuntimeState.Workareas:CurrentWorkarea:GetValue(7))
    DbGoTop()
    FOR VAR row := 1 TO 3
        Assert.Equal(row == 3, (LOGIC)FieldGet(3))
        Assert.Equal(IIF(row == 2, "X", "C"), (STRING)FieldGet(4))
        Assert.Equal("C", (STRING)FieldGet(5))
        Assert.Equal(row, (INT)FieldGet(6))
        DbSkip()
    NEXT

    __SqlSelectCommon("SELECT ISBLANK({}) AS emptyday, ISBLANK({/:}) AS emptytime, " + ;
        "VARTYPE({^2024-02-29}) AS daytype FROM scalar_src WHERE id = 1 INTO CURSOR scalar_dates")
    Assert.True((LOGIC)FieldGet(1))
    Assert.True((LOGIC)FieldGet(2))
    Assert.Equal("D", (STRING)FieldGet(3))

    SELECT ISBLANK(.NULL.) AS nullval, ISBLANK(.F.) AS flagval, ISBLANK(0) AS zeroval, ISBLANK(CHR(9)) AS tabval ;
        FROM scalar_src WHERE id = 1 INTO CURSOR scalar_blank
    FOR VAR pos := 1 TO 4
        Assert.False((LOGIC)RuntimeState.Workareas:CurrentWorkarea:GetValue(pos))
    NEXT
    RETURN

FUNCTION CheckScalarPredicates() AS VOID
    CreateScalarRows()
    VAR ansi := RuntimeState.GetValue<LOGIC>(Set.SqlAnsi)
    TRY
        FOREACH VAR setting IN <LOGIC>{FALSE, TRUE}
            RuntimeState.SetValue(Set.SqlAnsi, setting)
            SELECT INLIST('AB', 'ABC') AS listed, 'AB' IN ('ABC') AS sqlin, ;
                BETWEEN(id, qty, 0) AS outside, BETWEEN(id, 0, qty) AS unknownval ;
                FROM scalar_src WHERE id = 1 INTO CURSOR scalar_cmp
            Assert.Equal((USUAL)"AB" = (USUAL)"ABC", (LOGIC)FieldGet(1))
            Assert.Equal(!setting, (LOGIC)FieldGet(2))
            Assert.False((LOGIC)FieldGet(3))
            Assert.Same(DBNull.Value, RuntimeState.Workareas:CurrentWorkarea:GetValue(4))
            DbCloseArea()
            DbSelectArea("scalar_src")
        NEXT
    FINALLY
        RuntimeState.SetValue(Set.SqlAnsi, ansi)
    END TRY
    Assert.True(DbCreateOrder("byday",, "dayval"))
    OrdSetFocus(0)
    LOCAL ids := NULL_ARRAY AS ARRAY
    SELECT id FROM scalar_src WHERE dayval = TTOD(DTOT({^2024-02-29})) INTO ARRAY ids
    Assert.Equal(1, RuntimeState.Tally)
    Assert.Equal(2, (INT)ids[1])
    SELECT id FROM scalar_src WHERE ISNULL(qty) INTO ARRAY ids
    Assert.Equal(1, RuntimeState.Tally)
    Assert.Equal(1, (INT)ids[1])
    SELECT id FROM scalar_src WHERE NVL(opt, 'missing') == 'missing' INTO ARRAY ids
    Assert.Equal(1, RuntimeState.Tally)
    Assert.Equal(2, (INT)ids[1])
    SELECT id FROM scalar_src WHERE EVL(opt, 'missing') == 'missing' INTO ARRAY ids
    Assert.Equal(1, RuntimeState.Tally)
    Assert.Equal(3, (INT)ids[1])
    SELECT id FROM scalar_src WHERE IIF(ISNULL(qty), .F., CAST(qty AS I NOT NULL) = 0) INTO ARRAY ids
    Assert.Equal(1, RuntimeState.Tally)
    Assert.Equal(3, (INT)ids[1])
    SELECT a.id FROM scalar_src a JOIN scalar_src b ON a.id = b.id AND BETWEEN(b.qty, 0, 25) ;
        WHERE INLIST(a.id, 2, 3) ORDER BY ROUND(a.qty, 0) INTO ARRAY ids
    Assert.Equal(2, RuntimeState.Tally)
    Assert.Equal(3, (INT)ids[1])
    Assert.Equal(2, (INT)ids[2])
    SELECT id FROM scalar_src WHERE id IN (SELECT id FROM scalar_src WHERE ISNULL(DTOT(dayval))) INTO ARRAY ids
    Assert.Equal(1, RuntimeState.Tally)
    Assert.Equal(1, (INT)ids[1])
    SELECT ISNULL(qty) AS missing, COUNT(*) AS hits FROM scalar_src ;
        GROUP BY ISNULL(qty) HAVING BETWEEN(COUNT(*), 2, 3) INTO CURSOR scalar_group
    Assert.Equal(1, RuntimeState.Tally)
    Assert.False((LOGIC)FieldGet(1))
    Assert.Equal(2, (INT)FieldGet(2))
    RETURN

FUNCTION CheckScalarWrites() AS VOID
    CreateScalarRows()
    CREATE CURSOR scalar_dest (id I, qty I NULL, dayval D NULL, stamp T NULL, ;
        missing L, listed L NULL, inrange L NULL, rounded I NULL)
    INSERT INTO scalar_dest (id, qty, dayval, stamp) ;
        SELECT id, qty, TTOD(stamp), DTOT(dayval) FROM scalar_src ORDER BY id
    Assert.Equal(3, RuntimeState.Tally)
    UPDATE scalar_dest SET missing = ISNULL(qty), listed = INLIST(qty, 25), inrange = BETWEEN(qty, 1, 25), ;
        rounded = ROUND(qty, -1), stamp = DTOT(dayval), dayval = TTOD(stamp) WHERE INLIST(id, 1, 2)
    Assert.Equal(2, RuntimeState.Tally)
    DbGoTop()
    Assert.True((LOGIC)FieldGet(5))
    FOR VAR n := 2 TO 8
        IF n != 5
            Assert.Same(DBNull.Value, RuntimeState.Workareas:CurrentWorkarea:GetValue(n))
        ENDIF
    NEXT
    DbSkip()
    Assert.True((DATE)FieldGet(3) == SToD("20240229"))
    Assert.Equal(System.DateTime{2024, 2, 29}, (System.DateTime)FieldGet(4))
    Assert.False((LOGIC)FieldGet(5))
    Assert.True((LOGIC)FieldGet(6))
    Assert.True((LOGIC)FieldGet(7))
    Assert.Equal(30, (INT)FieldGet(8))
    DELETE FROM scalar_dest WHERE ISNULL(ROUND(qty, 0))
    Assert.Equal(1, RuntimeState.Tally)
    DbGoTop()
    Assert.True(Deleted())

    DbSelectArea("scalar_src")
    UPDATE scalar_src SET qty = ICASE(ISNULL(qty), NVL(qty, 7), EVL(CAST(qty AS I NOT NULL), 8))
    Assert.Equal(3, RuntimeState.Tally)
    DbGoTop()
    Assert.Equal(7, (INT)FieldGet(2))
    DbSkip()
    Assert.Equal(25, (INT)FieldGet(2))
    DbSkip()
    Assert.Equal(8, (INT)FieldGet(2))

    XSharp.RDD.DbRuleEvaluation.CompilePredicate := NULL
    CREATE CURSOR scalar_rule (qty I NULL CHECK ISNULL(qty) OR BETWEEN(ROUND(qty, 0), 1, 3))
    INSERT INTO scalar_rule VALUES (NIL)
    INSERT INTO scalar_rule VALUES (3)
    Assert.ThrowsAny<Exception>({ =>
        UPDATE scalar_rule SET qty = 4 WHERE qty = 3
    })
    DbGoBottom()
    Assert.Equal(3, (INT)FieldGet(1))
    RETURN

FUNCTION CheckScalarFailures() AS VOID
    CreateScalarRows()
    RuntimeState.Tally := 7
    Assert.ThrowsAny<Exception>({ =>
        SELECT ISNULL(ROUND(qty)) AS missing FROM scalar_src INTO CURSOR bad_scalar
    })
    Assert.ThrowsAny<Exception>({ =>
        UPDATE scalar_src SET dayval = TTOD(stamp, 1)
    })
    Assert.ThrowsAny<Exception>({ =>
        DELETE FROM scalar_src WHERE INLIST(id)
    })
    FOREACH VAR invalid IN <STRING>{"DTOT(1)", "TTOD(1)", "ROUND('bad', 0)"}
        Assert.ThrowsAny<Exception>({ => __SqlSelectCommon("SELECT " + invalid + " AS bad FROM scalar_src INTO CURSOR bad_scalar") })
    NEXT
    FOREACH VAR wrongArity IN <STRING>{"NVL(qty)", "NVL(qty, 0, 1)", "EVL(qty)", "EVL(qty, 0, 1)", ;
            "ISBLANK()", "ISBLANK(qty, 0)", "VARTYPE()", "VARTYPE(qty, .T., .F.)", "ICASE(.T.)", "IIF(.T., 1)"}
        Assert.ThrowsAny<Exception>({ => __SqlSelectCommon("SELECT " + wrongArity + ;
            " AS bad FROM scalar_src WHERE id < 0 INTO CURSOR bad_scalar") })
    NEXT
    Assert.ThrowsAny<Exception>({ =>
        SELECT UnknownScalar(id) AS bogus FROM scalar_src INTO CURSOR bad_scalar
    })
    Assert.False(Used("bad_scalar"))
    Assert.Equal("SCALAR_SRC", Alias():ToUpperInvariant())
    Assert.Equal(7, RuntimeState.Tally)
    DbGoTo(2)
    Assert.False(Deleted())
    Assert.True((DATE)FieldGet(3) == SToD("20240229"))
    RETURN

END NAMESPACE

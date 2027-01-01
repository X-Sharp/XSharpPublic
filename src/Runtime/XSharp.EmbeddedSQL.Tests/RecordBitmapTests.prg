USING System
USING XSharp.Data
USING Xunit
USING Check := Xunit.Assert

BEGIN NAMESPACE XSharp.EmbeddedSQL.Tests

PUBLIC CLASS RecordBitmapTests
    PRIVATE STATIC METHOD Verify(bitmap AS RecordBitmap, expected AS LOGIC[]) AS VOID
        Check.Equal(expected:Length, bitmap:Length)
        VAR count := 0
        VAR nextRec := 0
        FOR VAR i := expected:Length DOWNTO 1
            IF expected[i]
                count++
                nextRec := i
            ENDIF
            Check.Equal(expected[i], bitmap:GetMatchState(i) == RecordBitmap.RecordMatchState.Match)
            Check.Equal(nextRec, bitmap:NextMatch(i))
        NEXT
        Check.Equal(nextRec, bitmap:NextMatch(-1))
        Check.Equal(0, bitmap:NextMatch(expected:Length + 1))
        Check.Equal(RecordBitmap.RecordMatchState.NoMatch, bitmap:GetMatchState(0))
        Check.Equal(RecordBitmap.RecordMatchState.NoMatch, bitmap:GetMatchState(expected:Length + 1))
        Check.Equal(count, bitmap:CountMatches())
        Check.Equal(count == expected:Length, bitmap:IsAllMatch())
        RETURN

    [Fact];
    PUBLIC METHOD WordBoundaries() AS VOID
        VAR random := Random{173}
        FOREACH VAR size IN <INT>{0, 1, 31, 32, 33, 63, 64, 65, 4095, 4096, 4097}
            VAR bitmap := RecordBitmap{}
            bitmap:Length := size
            VAR expected := LOGIC[]{size}
            Verify(bitmap, expected)
            FOR VAR i := 1 TO size
                IF random:Next(5) == 0 .OR. i == size
                    expected[i] := TRUE
                    bitmap:SetMatchState(i, RecordBitmap.RecordMatchState.Match)
                ENDIF
            NEXT
            Verify(bitmap, expected)
            VAR copy := bitmap:Clone()
            bitmap:Clear()
            Verify(copy, expected)
            Verify(bitmap, LOGIC[]{size})
            copy:Not()
            FOR VAR i := 1 TO size
                expected[i] := !expected[i]
            NEXT
            Verify(copy, expected)
            bitmap:Fill()
            Check.True(bitmap:IsAllMatch())
            Check.Equal(size, bitmap:CountMatches())
            bitmap:Not()
            Verify(bitmap, LOGIC[]{size})
        NEXT
        RETURN

    [Fact];
    PUBLIC METHOD GrowthAndTruncation() AS VOID
        VAR bitmap := RecordBitmap{}
        bitmap:SetMatchState(-1, RecordBitmap.RecordMatchState.Match)
        bitmap:SetMatchState(0, RecordBitmap.RecordMatchState.Match)
        Verify(bitmap, LOGIC[]{0})
        bitmap:SetMatchState(32, RecordBitmap.RecordMatchState.NoMatch)
        Verify(bitmap, LOGIC[]{32})
        bitmap:SetMatchState(4097, RecordBitmap.RecordMatchState.Match)
        bitmap:SetMatchState(4097, RecordBitmap.RecordMatchState.Match)
        Check.Equal(4097, bitmap:NextMatch(1))
        Check.Equal(1, bitmap:CountMatches())
        bitmap:Fill()
        Check.Equal(4097, bitmap:CountMatches())
        bitmap:Length := 31
        bitmap:SetMatchState(30, RecordBitmap.RecordMatchState.NoMatch)
        bitmap:Length := 4097
        VAR expected := LOGIC[]{4097}
        FOR VAR i := 1 TO 31
            expected[i] := i != 30
        NEXT
        Verify(bitmap, expected)
        bitmap:Length := -1
        Verify(bitmap, LOGIC[]{0})
        RETURN

    [Theory, InlineData(0, 65), InlineData(65, 0), InlineData(31, 32), InlineData(32, 31)];
    [InlineData(63, 4097), InlineData(4097, 63), InlineData(65, 65)];
    PUBLIC METHOD UnequalLengths(first AS INT, second AS INT) AS VOID
        VAR lhs := RecordBitmap{}
        VAR rhs := RecordBitmap{}
        lhs:Length := first
        rhs:Length := second
        VAR rightBits := LOGIC[]{second}
        VAR either := LOGIC[]{Math.Max(first, second)}
        VAR both := LOGIC[]{either:Length}
        FOR VAR i := 1 TO either:Length
            VAR a := i <= first .AND. i % 2 == 0
            VAR b := i <= second .AND. i % 3 == 0
            IF a
                lhs:SetMatchState(i, RecordBitmap.RecordMatchState.Match)
            ENDIF
            IF b
                rhs:SetMatchState(i, RecordBitmap.RecordMatchState.Match)
                rightBits[i] := TRUE
            ENDIF
            either[i] := a .OR. b
            both[i] := a .AND. b
        NEXT
        VAR combined := lhs:Clone()
        combined:Or(rhs)
        lhs:And(rhs)
        Verify(combined, either)
        Verify(lhs, both)
        rhs:And(rhs)
        rhs:Or(rhs)
        Verify(rhs, rightBits)
        RETURN
END CLASS

END NAMESPACE

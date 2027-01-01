//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
USING System
USING System.Collections.Generic
USING XSharp.Parsers

BEGIN NAMESPACE XSharp.Data.Sql

// Per-execution scratch. Reusing the expression never shares buffers with parsed syntax.
INTERNAL STRUCTURE SqlExpressionCache
    PRIVATE _arguments AS USUAL[]
    PRIVATE _literals AS IList<USUAL>
    PRIVATE _membership AS SqlMembershipBucket
    PRIVATE _probes AS INT
    PRIVATE CONST MinMembershipCount := 16 AS INT

    // A reentrant call must never see an array still being filled or evaluated.
    INTERNAL METHOD TakeArguments(count AS INT) AS USUAL[]
        VAR values := SELF:_arguments
        SELF:_arguments := NULL
        RETURN values ?? USUAL[]{count}

    INTERNAL METHOD ReturnArguments(values AS USUAL[]) AS VOID
        SELF:_arguments := values
        RETURN

    INTERNAL METHOD LiteralValues(items AS List<SqlExpressionPlan>, spill AS LOGIC) AS IList<USUAL>
        IF SELF:_literals == NULL
            IF spill
                VAR rows := SqlScalarRows{}
                FOREACH VAR item IN items
                    rows:Add(item:Value())
                NEXT
                SELF:_literals := rows
            ELSE
                VAR values := USUAL[]{items:Count}
                FOR VAR i := 0 TO items:Count - 1
                    values[i + 1] := items[i]:Value()
                NEXT
                SELF:_literals := values
            ENDIF
        ENDIF
        RETURN SELF:_literals

    PRIVATE METHOD CompatibleBucket(candidate AS USUAL) AS SqlMembershipBucket
        RETURN IIF(SELF:_membership != NULL .AND. SELF:_membership:Compatible(candidate), SELF:_membership, NULL)

    INTERNAL METHOD PrepareExtremum(candidate AS USUAL, count AS INT, op AS XTokenType, isAll AS LOGIC, ;
        order OUT XTokenType, remaining OUT INT) AS SqlMembershipBucket
        remaining := 0
        order := XTokenType.EQ
        IF count < MinMembershipCount
            RETURN NULL
        ENDIF
        VAR bucket := SELF:CompatibleBucket(candidate)
        IF bucket == NULL .AND. SELF:_probes < 2
            // Early matches can be cheaper than inspecting the entire prepared list.
            order := SqlMembershipBucket.ExtremumOperator(op, isAll)
            IF order != XTokenType.EQ
                remaining := Math.Max(MinMembershipCount, count >> 1)
            ENDIF
        ENDIF
        RETURN bucket

    // Delay allocation until the second probe. One-row and highly selective
    // queries often consume a prepared list only once.
    INTERNAL METHOD MembershipLookup(candidate AS USUAL, values AS IList<USUAL>, ;
        order := XTokenType.EQ AS XTokenType) AS SqlMembershipBucket
        IF values:Count < MinMembershipCount .OR. SqlValue.IsUnknown(candidate)
            RETURN NULL
        ENDIF
        IF SELF:_probes < 2
            SELF:_probes++
            IF SELF:_probes == 2
                TRY
                    SELF:_membership := SqlMembershipBucket.TryBuild(values, order)
                CATCH AS SqlSpillException
                    // The complete operand list is still available for linear comparison.
                    System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.HashFallbacks)
                END TRY
            ENDIF
        ENDIF
        RETURN SELF:CompatibleBucket(candidate)
END STRUCTURE

END NAMESPACE

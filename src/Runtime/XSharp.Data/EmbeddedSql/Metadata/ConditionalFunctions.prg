//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING XSharp.Data.Query
USING XSharp.Parsers
USING XSharp.RDD
USING XSharp.RDD.Enums

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL PARTIAL STRUCTURE SqlFunctionInference
    // A mixed conditional has no common DBF column. VFP checks the sampled
    // branch against the outer operand but compares the actual values row by row.
    INTERNAL METHOD MembershipType(expression AS SqlExpressionContext) AS STRING
        IF RuntimeState.Dialect == XSharpDialect.FoxPro .AND. ;
           SqlExpressionContext.Unwrap(expression) IS SqlFunctionCallExpressionContext VAR fn
            VAR kind := fn:FunctionToken:Type
            IF SqlFunctionMetadata.IsConditional(kind)
                VAR selected := SELF:Sampler:PreferredArgument(kind, fn:Exprs)
                IF selected >= 0
                    RETURN SELF:Argument(fn:Exprs[selected])?:TypeCode
                ENDIF
            ENDIF
        ENDIF
        RETURN NULL

    PRIVATE METHOD Widen(tokenType AS XTokenType, args AS IList<SqlExpressionContext>, incompatible OUT LOGIC, integerResult OUT LOGIC) AS SqlFieldDefinition
        incompatible := FALSE
        integerResult := TRUE
        VAR sampled := FALSE
        VAR preferred := -1
        LOCAL chosen := NULL AS SqlFieldDefinition
        LOCAL merged := NULL AS SqlFieldDefinition
        LOCAL sawNull := FALSE AS LOGIC
        FOR VAR i := 0 TO args:Count - 1
            IF !SqlFunctionMetadata.IsValueArgument(tokenType, i, args:Count)
                LOOP
            ENDIF
            IF SqlExpressionAnalysis.IsNullLiteralExpression(args[i])
                sawNull := TRUE
                LOOP
            ENDIF
            VAR operand := SELF:Operand(args[i])
            integerResult := integerResult .AND. operand:IntegerResult
            VAR branch := operand:Field
            IF branch == NULL
                RETURN NULL
            ENDIF
            // No sampling is needed for numeric results or equal-width branches.
            IF !sampled .AND. merged?:FieldType == DbFieldType.Character .AND. branch:FieldType == DbFieldType.Character .AND. ;
               merged:Width != branch:Width .AND. tokenType != XTokenType.MIN .AND. tokenType != XTokenType.MAX
                sampled := TRUE
                preferred := SELF:Sampler:PreferredArgument(tokenType, args)
                IF preferred >= 0 .AND. preferred < i .AND. !SqlExpressionAnalysis.IsNullLiteralExpression(args[preferred])
                    chosen := merged
                ENDIF
            ENDIF
            IF i == preferred
                chosen := branch
            ENDIF
            IF merged == NULL
                merged := Definition(branch:TypeCode, branch:Width, branch:Decimals)
            ELSEIF !SqlFieldWidening.TryWiden(merged, branch, OUT merged)
                incompatible := TRUE
                RETURN NULL
            ENDIF
        NEXT
        IF chosen?:FieldType == DbFieldType.Character .AND. merged?:FieldType == DbFieldType.Character
            RETURN Definition("C", chosen:Width)
        ENDIF
        // Keep enough numeric precision for later rows. A narrow first fallback
        // can otherwise overflow the DBF result column on the next record.
        IF merged?:FieldType == DbFieldType.Integer .AND. (tokenType == XTokenType.FN_NVL .OR. tokenType == XTokenType.FN_EVL)
            RETURN Definition("N", 11)
        ENDIF
        IF merged == NULL .AND. sawNull
            RETURN Definition("L", 1)
        ENDIF
        RETURN merged
END STRUCTURE

END NAMESPACE

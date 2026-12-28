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
    PRIVATE STATIC METHOD TryWidth(expression AS SqlExpressionContext, width OUT INT) AS LOGIC
        RETURN SqlExpressionAnalysis.TryExtractIntLiteral(expression, OUT width) .AND. width > 0 .AND. width <= 254

    PRIVATE METHOD CharacterField(tokenType AS XTokenType, args AS IList<SqlExpressionContext>, argCount AS INT) AS SqlFieldDefinition
        SWITCH tokenType
        CASE XTokenType.FN_UPPER
        CASE XTokenType.FN_LOWER
        CASE XTokenType.FN_PROPER
        CASE XTokenType.FN_ALLTRIM
        CASE XTokenType.FN_LTRIM
        CASE XTokenType.FN_RTRIM
        CASE XTokenType.FN_TRIM
            IF argCount >= 1
                VAR source := SELF:Argument(args[0])
                IF source != NULL .AND. (source:FieldType == DbFieldType.Character .OR. ;
                   source:FieldType == DbFieldType.VarChar .OR. source:FieldType == DbFieldType.Memo)
                    IF source:FieldType == DbFieldType.Memo .AND. RuntimeState.Dialect == XSharpDialect.FoxPro
                        RETURN SqlVfpDialectMetadata.MemoText(args[0], source, SELF)
                    ENDIF
                    RETURN Definition(source:TypeCode, source:Width)
                ENDIF
            ENDIF
        CASE XTokenType.FN_LEFT
        CASE XTokenType.FN_RIGHT
            IF argCount == 2 .AND. TryWidth(args[1], OUT VAR sliceWidth)
                VAR source := SELF:Argument(args[0])
                IF source != NULL .AND. source:FieldType == DbFieldType.Character
                    sliceWidth := Math.Min(sliceWidth, Math.Max(1, source:Width))
                ENDIF
                RETURN Definition("C", sliceWidth)
            ENDIF
        CASE XTokenType.FN_SUBSTR
            IF argCount == 3 .AND. TryWidth(args[2], OUT VAR subWidth)
                IF SqlExpressionAnalysis.TryExtractIntLiteral(args[1], OUT VAR start) .AND. start > 0
                    VAR source := SELF:Argument(args[0])
                    IF source?:FieldType == DbFieldType.Character
                        subWidth := Math.Min(subWidth, Math.Max(1, source:Width - start + 1))
                    ENDIF
                ENDIF
                RETURN Definition("C", subWidth)
            ELSEIF argCount == 2 .AND. SqlExpressionAnalysis.TryExtractIntLiteral(args[1], OUT VAR startPos) .AND. startPos >= 1
                VAR source := SELF:Argument(args[0])
                IF source != NULL .AND. source:FieldType == DbFieldType.Character
                    RETURN Definition("C", Math.Min(254, Math.Max(1, source:Width - startPos + 1)))
                ENDIF
            ENDIF
        CASE XTokenType.FN_REPLICATE
            IF argCount == 2 .AND. SqlExpressionAnalysis.TryExtractIntLiteral(args[1], OUT VAR repeats) .AND. repeats > 0
                VAR source := SELF:Argument(args[0])
                IF source != NULL .AND. source:FieldType == DbFieldType.Character
                    VAR width := source:Width * repeats
                    RETURN IIF(width > 254, Definition("M", 4), Definition("C", Math.Max(1, width)))
                ENDIF
            ENDIF
        OTHERWISE
            RETURN FixedCharacterField(tokenType, args, argCount)
        END SWITCH
        RETURN NULL

    PRIVATE STATIC METHOD FixedCharacterField(tokenType AS XTokenType, args AS IList<SqlExpressionContext>, ;
        argCount AS INT) AS SqlFieldDefinition
        SWITCH tokenType
        CASE XTokenType.FN_CHR
        CASE XTokenType.FN_VARTYPE
        CASE XTokenType.FN_TYPE
            RETURN IIF(argCount >= 1, Definition("C", 1), NULL)
        CASE XTokenType.FN_DTOS
            RETURN IIF(argCount == 1, Definition("C", 8), NULL)
        CASE XTokenType.FN_DTOC
            IF argCount == 1
                RETURN Definition("C", 10)
            ELSEIF argCount == 2 .AND. SqlExpressionAnalysis.TryExtractIntLiteral(args[1], OUT VAR mode) .AND. mode == 1
                RETURN Definition("C", 8)
            ENDIF
        CASE XTokenType.FN_SPACE
            IF argCount == 1 .AND. TryWidth(args[0], OUT VAR spaceWidth)
                RETURN Definition("C", spaceWidth)
            ENDIF
        CASE XTokenType.FN_PADR
        CASE XTokenType.FN_PADL
        CASE XTokenType.FN_PADC
        CASE XTokenType.FN_STR
            IF tokenType == XTokenType.FN_STR .AND. argCount == 1
                RETURN Definition("C", 10)
            ELSEIF (argCount == 2 .OR. argCount == 3) .AND. TryWidth(args[1], OUT VAR width)
                RETURN Definition("C", width)
            ENDIF
        END SWITCH
        RETURN NULL
END STRUCTURE

END NAMESPACE

//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING System.Text
USING XSharp.Parsers
USING XSharp.Data.Sql
USING XSharp.Data
USING XSharp
USING XSharp.RDD
USING XSharp.RDD.Enums
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.Data.Query

// Describe the value computed by the tag, independently of the comparison bound.
// Integer intermediates widen to Int64. Numeric fields use binary64, even at scale zero.
INTERNAL STRUCTURE ExpressionIndexKey
    INTERNAL Kind AS STRING
    INTERNAL Width AS INT
    PRIVATE magnitude AS REAL8

    INTERNAL STATIC METHOD TryBind(expr AS SqlExpressionContext, rdd AS IRdd, aliases AS IDictionary<STRING, STRING>, ;
        source OUT STRING, shape OUT ExpressionIndexKey, implicitFields := FALSE AS LOGIC) AS LOGIC
        VAR text := StringBuilder{}
        VAR hasField := FALSE
        shape := Describe(expr, rdd, aliases, implicitFields, text, REF hasField)
        source := NULL
        IF !hasField .OR. shape:Kind == NULL
            RETURN FALSE
        ENDIF
        IF shape:Kind == "X"
            shape:Kind := NULL // explicitly trusted, use the actual tag metadata
        ELSEIF shape:Kind == "I"
            shape:Kind := "N"
        ENDIF
        source := text:ToString()
        RETURN TRUE

    PRIVATE STATIC METHOD Describe(expr AS SqlExpressionContext, rdd AS IRdd, aliases AS IDictionary<STRING, STRING>, ;
        implicitFields AS LOGIC, text AS StringBuilder, hasField REF LOGIC) AS ExpressionIndexKey
        VAR invalid := ExpressionIndexKey{}
        IF expr IS SqlParenExpressionContext VAR paren
            text:Append("(")
            VAR inner := Describe(paren:Expr, rdd, aliases, implicitFields, text, REF hasField)
            text:Append(")")
            RETURN inner
        ENDIF
        IF expr IS SqlNameExpressionContext VAR name
            LOCAL pos AS INT
            IF aliases == NULL
                pos := XBasePredicateBinder.FieldPosition(name, rdd, implicitFields)
            ELSEIF QueryOptimizer.TryExtractSingleTableField(name, aliases, OUT VAR table, OUT VAR column) .AND. ;
                String.Equals(table, rdd:Alias, StringComparison.OrdinalIgnoreCase)
                pos := rdd:FieldIndex(column)
            ELSE
                RETURN invalid
            ENDIF
            IF pos <= 0
                RETURN invalid
            ENDIF
            VAR field := rdd:GetField(pos)
            IF field:IsNullable .OR. (field:IsBinary .AND. field:FieldType != DbFieldType.Integer) .OR. rdd:FieldIndex(field:Name) != pos
                RETURN invalid
            ENDIF
            text:Append(field:Name)
            hasField := TRUE
            SWITCH field:FieldType
            CASE DbFieldType.Integer WHEN field:Length == 4
                RETURN ExpressionIndexKey{}{Kind := "I", magnitude := 2147483648.0}
            CASE DbFieldType.Character
                RETURN ExpressionIndexKey{}{Kind := "C", Width := field:Length}
            CASE DbFieldType.Date
                RETURN ExpressionIndexKey{}{Kind := "D"}
            CASE DbFieldType.Number
                RETURN ExpressionIndexKey{}{Kind := "N", magnitude := Math.Pow(10.0, field:Length)}
            END SWITCH
            RETURN invalid
        ENDIF
        IF expr IS SqlLiteralExpressionContext VAR literal .AND. literal:Token:Type == XTokenType.STRING_CONST
            VAR value := literal:DecodeString()
            IF value != NULL .AND. QueryOptimizer.IsPrintableAscii(value)
                text:Append(literal:Token:Text)
                RETURN ExpressionIndexKey{}{Kind := "C", Width := value:Length}
            ENDIF
            RETURN invalid
        ENDIF
        IF expr IS SqlFunctionCallExpressionContext VAR call
            RETURN DescribeCall(call, rdd, aliases, implicitFields, text, REF hasField)
        ENDIF
        IF ExpressionAnalysis.TryExtractIntLiteral(expr, OUT VAR number)
            text:Append(expr:ToString())
            RETURN ExpressionIndexKey{}{Kind := "I", magnitude := Math.Abs((REAL8)number)}
        ENDIF
        IF expr IS SqlPrefixExpressionContext VAR prefix .AND. ;
           (prefix:Op:Type == XTokenType.PLUS .OR. prefix:Op:Type == XTokenType.MINUS)
            text:Append(prefix:Op:Text):Append(" ")
            VAR arg := Describe(prefix:Expr, rdd, aliases, implicitFields, text, REF hasField)
            IF arg:Kind == "N" .OR. (arg:Kind == "I" .AND. (prefix:Op:Type == XTokenType.PLUS .OR. arg:magnitude <= Int32.MaxValue))
                RETURN arg
            ENDIF
        ENDIF
        IF expr IS SqlBinaryExpressionContext VAR binary
            VAR op := binary:Op:Type
            IF op != XTokenType.PLUS .AND. op != XTokenType.MINUS .AND. op != XTokenType.MULT
                RETURN invalid
            ENDIF
            VAR lhs := Describe(binary:Left, rdd, aliases, implicitFields, text, REF hasField)
            text:Append(" "):Append(binary:Op:Text):Append(" ")
            VAR rhs := Describe(binary:Right, rdd, aliases, implicitFields, text, REF hasField)
            IF op == XTokenType.PLUS .AND. lhs:Kind == "C" .AND. rhs:Kind == "C" .AND. lhs:Width <= 240 - rhs:Width
                RETURN ExpressionIndexKey{}{Kind := "C", Width := lhs:Width + rhs:Width}
            ENDIF
            IF lhs:IsNumber .AND. rhs:IsNumber
                VAR integral := lhs:Kind == "I" .AND. rhs:Kind == "I"
                VAR limit := IIF(op == XTokenType.MULT, lhs:magnitude * rhs:magnitude, lhs:magnitude + rhs:magnitude)
                IF !Double.IsInfinity(limit) .AND. (!integral .OR. limit < 9223372036854775808.0)
                    RETURN ExpressionIndexKey{}{Kind := IIF(integral, "I", "N"), magnitude := limit}
                ENDIF
            ENDIF
        ENDIF
        RETURN invalid

    PRIVATE STATIC METHOD DescribeCall(call AS SqlFunctionCallExpressionContext, rdd AS IRdd, ;
        aliases AS IDictionary<STRING, STRING>, implicitFields AS LOGIC, text AS StringBuilder, hasField REF LOGIC) AS ExpressionIndexKey
        VAR invalid := ExpressionIndexKey{}
        VAR count := call:Exprs:Count
        VAR kind := call:FunctionToken:Type
        IF kind == XTokenType.ID
            kind := SQLParser.LookupFunction(call:FunctionToken:Text)
        ENDIF
        VAR trusted := kind == XTokenType.UNRECOGNIZED .AND. SqlIndexExpression.Trusted
        IF count == 0 .OR. (!trusted .AND. !SqlFunctionClassification.IsPureFunction(kind, count))
            RETURN invalid
        ENDIF
        text:Append(call:FunctionToken:Text):Append("(")
        VAR arg := Describe(call:Exprs[0], rdd, aliases, implicitFields, text, REF hasField)
        IF arg:Kind == NULL
            RETURN invalid
        ENDIF
        FOR VAR i := 1 TO count - 1
            text:Append(",")
            IF Describe(call:Exprs[i], rdd, aliases, implicitFields, text, REF hasField):Kind == NULL
                RETURN invalid
            ENDIF
        NEXT
        text:Append(")")
        IF trusted
            RETURN ExpressionIndexKey{}{Kind := "X"}
        ENDIF
        IF kind == XTokenType.FN_DTOS .AND. count == 1 .AND. arg:Kind == "D"
            RETURN ExpressionIndexKey{}{Kind := "C", Width := 8}
        ENDIF
        IF arg:Kind != "C"
            RETURN invalid
        ENDIF
        IF count == 1 .AND. (kind == XTokenType.FN_LOWER .OR. kind == XTokenType.FN_UPPER)
            RETURN arg
        ENDIF
        IF count == 2 .AND. (kind == XTokenType.FN_LEFT .OR. kind == XTokenType.FN_RIGHT .OR. kind == XTokenType.FN_PADR) .AND. ;
           ExpressionAnalysis.TryExtractIntLiteral(call:Exprs[1], OUT VAR width) .AND. width > 0 .AND. width <= 240
            arg:Width := IIF(kind == XTokenType.FN_PADR, width, Math.Min(arg:Width, width))
            RETURN arg
        ENDIF
        RETURN invalid

    PRIVATE PROPERTY IsNumber AS LOGIC GET SELF:Kind == "I" .OR. SELF:Kind == "N"
END STRUCTURE

END NAMESPACE
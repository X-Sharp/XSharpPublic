// Context.prg
// Created by    : nikos
// Creation Date : 11/15/2025 11:05:07 PM
// Created for   :
// WorkStation   : DESKTOP-TJFSDLK

USING System
USING System.Collections.Generic
USING System.Text
USING System.Diagnostics
USING XSharp.RDD.Support
USING XSharp.RDD.Enums

BEGIN NAMESPACE XSharp.Parsers

ABSTRACT CLASS SqlExpressionContext
    INTERNAL METHOD ChildDependencies(tableAliases AS IDictionary<STRING,STRING>) AS IList<STRING>
        VAR result := List<STRING>{}
        SELF:ForEachChild({ child =>
            FOREACH VAR dep IN child:GetTableDependencies(tableAliases)
                IF !result:Contains(dep)
                    result:Add(dep)
                ENDIF
            NEXT
        })
        RETURN result

    INTERNAL STATIC METHOD Unwrap(expression AS SqlExpressionContext) AS SqlExpressionContext
        DO WHILE expression IS SqlParenExpressionContext VAR paren
            expression := paren:Expr
        ENDDO
        RETURN expression

    CONSTRUCTOR()
        RETURN

    ABSTRACT METHOD RenderString(sb AS StringBuilder) AS VOID
    OVERRIDE METHOD ToString() AS STRING
        VAR sb := StringBuilder{}
        SELF:RenderString(sb)
        RETURN sb:ToString()

    STATIC METHOD RenderToken(sb AS StringBuilder, token AS XToken) AS VOID
        IF token != NULL
            sb:Append(token:Leadingws)
            sb:Append(token:Text)
        ENDIF

    STATIC METHOD AppendLiteralValue(sb AS StringBuilder, value AS USUAL) AS VOID
        IF IsNil(value) .OR. value:IsNull
            sb:Append(".NULL.")
            RETURN
        ENDIF
        VAR boxed := (OBJECT)value
        VAR valueType := UsualType(boxed)
        SWITCH valueType
        CASE __UsualType.String
        CASE __UsualType.Memo
            VAR text := (STRING)boxed
            IF !text:Contains("'")
                sb:Append("'"):Append(text):Append("'")
            ELSEIF !text:Contains(e"\"")
                sb:Append(e"\""):Append(text):Append(e"\"")
            ELSEIF !text:Contains("]")
                sb:Append("["):Append(text):Append("]")
            ELSE
                VAR parts := text:Split(<CHAR>{c'\''})
                sb:Append("(")
                FOR LOCAL partIdx := 1 AS INT TO parts:Length
                    IF partIdx > 1
                        sb:Append("+Chr(39)+")
                    ENDIF
                    sb:Append("'"):Append(parts[partIdx]):Append("'")
                NEXT
                sb:Append(")")
            ENDIF
        CASE __UsualType.Logic
            sb:Append(IIF((LOGIC)boxed, ".T.", ".F."))
        CASE __UsualType.Date
            VAR dateVal := (DATE)boxed
            IF dateVal:IsEmpty
                sb:Append("{}")
            ELSE
                sb:Append("{^")
                sb:Append(dateVal:ToString("yyyy-MM-dd", System.Globalization.CultureInfo.InvariantCulture))
                sb:Append("}")
            ENDIF
        CASE __UsualType.DateTime
            VAR dtVal := (System.DateTime)boxed
            IF dtVal == System.DateTime.MinValue
                sb:Append("{/:}")
            ELSE
                sb:Append("{^")
                sb:Append(dtVal:ToString("yyyy-MM-dd HH:mm:ss.fff", System.Globalization.CultureInfo.InvariantCulture))
                sb:Append("}")
            ENDIF
        OTHERWISE
            IF valueType == __UsualType.Byte .OR. valueType == __UsualType.ShortInt .OR. ;
               valueType == __UsualType.Word .OR. valueType == __UsualType.Long .OR. ;
               valueType == __UsualType.DWord .OR. valueType == __UsualType.Int64 .OR. ;
               valueType == __UsualType.UInt64 .OR. valueType == __UsualType.Real4 .OR. ;
               valueType == __UsualType.Real8 .OR. valueType == __UsualType.Float .OR. ;
               valueType == __UsualType.Decimal .OR. ;
               valueType == __UsualType.Currency
                sb:Append(Convert.ToString(boxed, System.Globalization.CultureInfo.InvariantCulture))
            ELSE
                THROW Error{"Unsupported value type in SQL literal formatting"}
            ENDIF
        END SWITCH
        RETURN

    /// Visits immediate child expression nodes within the same query scope.
    /// Subquery SELECT bodies are separate scopes and are not visited here.
    VIRTUAL METHOD ForEachChild(visitor AS Action<SqlExpressionContext>) AS VOID
        RETURN

    VIRTUAL METHOD RenderStringWithFieldResolution(sb AS StringBuilder, tableAliases AS IDictionary<STRING,STRING>) AS VOID
        // Default implementation calls RenderString; override in derived classes as needed
        SELF:RenderString(sb)
        RETURN

    VIRTUAL METHOD GetTableDependencies(tableAliases AS IDictionary<STRING,STRING>) AS IList<STRING>
        // Default implementation returns empty list; override in derived classes as needed
        RETURN List<STRING>{}

    METHOD ToResolvedString(tableAliases AS IDictionary<STRING,STRING>) AS STRING
        VAR sb := StringBuilder{}
        SELF:RenderStringWithFieldResolution(sb, tableAliases)
        RETURN sb:ToString()
END CLASS
END NAMESPACE

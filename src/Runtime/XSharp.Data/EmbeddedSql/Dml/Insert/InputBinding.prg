//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING XSharp.Internal
USING XSharp.RDD.Support
USING XSharp.Data.Query
USING XSharp.RDD
USING System.Collections.Generic
USING System.Linq

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL STRUCTURE SqlInsertInput
    INTERNAL Fields AS STRING[]
    INTERNAL Values AS IList<USUAL>
    INTERNAL Source AS OBJECT
    INTERNAL FromMemvar AS LOGIC
    INTERNAL ReadProperties AS Action<IRdd, Dictionary<INT,USUAL>>

    INTERNAL METHOD Bind(target AS IRdd, sTable AS STRING) AS Dictionary<INT,USUAL>
        IF !SELF:FromMemvar .AND. SELF:Source == NULL_OBJECT
            VAR columns := SqlInsertColumn.Bind(target, SELF:Fields, SqlCommandPolicy.GuardWrites)
            VAR count := columns:Length
            IF SELF:Values:Count != count
                VAR tooFew := SELF:Values:Count < count
                THROW SqlErrors.Create(IIF(tooFew, SqlErrorCode.TooFewInsertValues, SqlErrorCode.TooManyArguments), ;
                    IIF(tooFew, "Not enough", "Too many") + " values specified for INSERT INTO " + sTable)
            ENDIF
            // VFP validates only the last assignment to a repeated column.
            VAR values := Dictionary<INT,USUAL>{count}
            FOR LOCAL i := 1 AS INT TO count
                values[columns[i]:Position] := SELF:Values[i - 1]
            NEXT
            RETURN values
        ENDIF
        VAR namedValues := Dictionary<INT,USUAL>{}
        IF SELF:FromMemvar
            FOR LOCAL pos := 1 AS INT TO target:FieldCount
                IF SqlEngine.TryGetInsertMemVar(target:GetField(pos), OUT VAR value)
                    namedValues[pos] := value
                ENDIF
            NEXT
        ELSEIF SELF:ReadProperties != NULL
            SELF:ReadProperties(target, namedValues)
        ELSE
            FOREACH VAR propName IN CollectObjectPropertyNames(SELF:Source)
                VAR pos := target:FieldIndex(propName)
                IF pos > 0
                    namedValues[pos] := IVarGet(SELF:Source, propName)
                ENDIF
            NEXT
        ENDIF
        RETURN namedValues

    PRIVATE STATIC METHOD CollectObjectPropertyNames(oValues AS OBJECT) AS List<STRING>
        VAR names := List<STRING>{}
        VAR seen := HashSet<STRING>{StringComparer.OrdinalIgnoreCase}
        IF oValues IS XSharp.IDynamicProperties VAR dynamicProperties
            AddObjectMemberNames(dynamicProperties:GetPropertyNames():Select({name => name:ToUpper()}), seen, names)
        ENDIF
        AddObjectMemberNames(OOPHelpers.IVarNames(oValues:GetType()), seen, names)
        RETURN names

    PRIVATE STATIC METHOD AddObjectMemberNames(members AS IEnumerable<STRING>, seen AS HashSet<STRING>, ;
        names AS List<STRING>) AS VOID
        IF members == NULL
            RETURN
        ENDIF
        FOREACH VAR name IN members
            IF !String.IsNullOrEmpty(name) .AND. seen:Add(name)
                names:Add(name)
            ENDIF
        NEXT
        RETURN
END STRUCTURE

END NAMESPACE

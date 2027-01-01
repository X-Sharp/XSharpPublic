//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING XSharp.Data
USING XSharp.Data.Query
USING XSharp.Internal
USING XSharp.Parsers
USING XSharp.RDD
USING XSharp.RDD.Support
USING XSharp.RDD.Enums

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL CLASS SqlDmlTargetInfo
    INTERNAL TargetAlias AS STRING
    INTERNAL TargetArea AS STRING
    INTERNAL Target AS IRdd
    INTERNAL TargetSourceIndex AS INT

    INTERNAL STATIC METHOD Resolve(targetName AS STRING, sourceContext AS FoxSelectContext, ;
        commandName AS STRING, validateOuterJoinRules AS LOGIC) AS SqlDmlTargetInfo
        VAR info := SqlDmlTargetInfo{}
        info:TargetAlias := AllTrim(targetName)
        info:TargetArea := info:TargetAlias
        info:TargetSourceIndex := -1

        IF sourceContext == NULL
            RETURN info
        ENDIF
        IF String.IsNullOrEmpty(info:TargetAlias)
            IF sourceContext:TableList:Count != 1
                THROW Error{commandName + " without an explicit target requires exactly one source"}
            ENDIF
            VAR singleAlias := SqlSourceBinding.SourceAlias(sourceContext, 0)
            IF sourceContext:DerivedTables:ContainsKey(singleAlias)
                THROW Error{"VFP " + commandName + " cannot target a derived table result"}
            ENDIF
            info:TargetAlias := singleAlias
            info:TargetArea := (STRING)sourceContext:TableList[0]
            info:TargetSourceIndex := 0
            RETURN info
        ENDIF
        IF !sourceContext:TableAliases:TryGetValue(info:TargetAlias, OUT VAR targetSourceName)
            RETURN info
        ENDIF
        IF sourceContext:DerivedTables:ContainsKey(info:TargetAlias)
            THROW Error{"VFP " + commandName + " cannot target a derived table result"}
        ENDIF

        info:TargetArea := targetSourceName
        FOR LOCAL sourceIndex := 0 AS INT TO sourceContext:TableList:Count - 1
            IF String.Equals(SqlSourceBinding.SourceAlias(sourceContext, sourceIndex), info:TargetAlias, StringComparison.OrdinalIgnoreCase)
                info:TargetSourceIndex := sourceIndex
                EXIT
            ENDIF
        NEXT
        IF info:TargetSourceIndex < 0
            THROW Error{commandName + " target alias was not found in its FROM source list"}
        ENDIF

        IF validateOuterJoinRules
            ValidateUpdateTargetOuterJoinRules(sourceContext, info:TargetSourceIndex)
        ENDIF
        RETURN info

    PRIVATE STATIC METHOD ValidateUpdateTargetOuterJoinRules(sourceContext AS FoxSelectContext, ;
        targetSourceIndex AS INT) AS VOID
        IF sourceContext:HasNestedJoinGroups
            VAR targetNullable := SqlJoinTreeAnalysis.IsSourceNullable(sourceContext:FromRoot, targetSourceIndex, ;
                FALSE, OUT VAR targetFound, OUT VAR targetInFullJoin)
            IF targetInFullJoin
                THROW Error{"VFP UPDATE target cannot participate in a FULL OUTER JOIN"}
            ELSEIF targetFound .AND. targetNullable
                THROW Error{"VFP UPDATE target cannot be the secondary source of an outer join"}
            ENDIF
            RETURN
        ENDIF

        FOR LOCAL joinIndex := 0 AS INT TO sourceContext:Joins:Count - 1
            VAR joinKind := sourceContext:Joins[joinIndex]:Kind
            IF joinKind == FoxSelectJoinKind.Left .AND. joinIndex + 1 == targetSourceIndex
                THROW Error{"VFP UPDATE target cannot be the secondary source of an outer join"}
            ELSEIF joinKind == FoxSelectJoinKind.Right .AND. targetSourceIndex <= joinIndex
                THROW Error{"VFP UPDATE target cannot be the secondary source of an outer join"}
            ELSEIF joinKind == FoxSelectJoinKind.Full .AND. targetSourceIndex <= joinIndex + 1
                THROW Error{"VFP UPDATE target cannot participate in a FULL OUTER JOIN"}
            ENDIF
        NEXT
        RETURN
END CLASS

END NAMESPACE

//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System.IO
USING System.Reflection

BEGIN NAMESPACE XSharp.RDD

// The expression planner is optional. Resolve only the matching runtime assembly
// and cache the delegate, never the work area or its candidates.
INTERNAL SEALED CLASS DbEvalPlan
    INTERNAL Contains AS Func<INT, LOGIC>
    INTERNAL Advance AS Func<INT, INT>
    INTERNAL Valid AS Func<DWORD, LOGIC>
    INTERNAL Parent AS DbEvalPlan
    INTERNAL Changed AS Action<INT>
    INTERNAL Generation AS INT64
    INTERNAL Invalid AS LOGIC

    // A nested action can affect every enclosing evaluation on this area.
    // Header and EOF writes advance the stream without changing membership.
    INTERNAL METHOD Written(before AS INT64, after AS INT64, record AS DWORD) AS VOID
        VAR plan := SELF
        DO WHILE plan != NULL
            IF plan:Generation != before .OR. record > Int32.MaxValue
                plan:Invalid := TRUE
            ELSEIF !plan:Invalid
                plan:Generation := after
                IF record > 0
                    plan:Changed((INT)record)
                ENDIF
            ENDIF
            plan := plan:Parent
        ENDDO
        RETURN

    PRIVATE STATIC INITONLY provider := Resolve() AS Func<Workarea, ICodeblock, LOGIC, DbEvalPlan>

    INTERNAL STATIC METHOD Create(area AS Workarea, block AS ICodeblock, jump AS LOGIC) AS DbEvalPlan
        IF provider == NULL
            RETURN NULL
        ENDIF
        RETURN provider(area, block, jump)

    PRIVATE STATIC METHOD Resolve() AS Func<Workarea, ICodeblock, LOGIC, DbEvalPlan>
        TRY
            VAR identity := TYPEOF(Workarea):Assembly:GetName()
            identity:Name := "XSharp.Data"
            VAR planner := Type.GetType("XSharp.Data.Query.XBasePredicateOptimizer, " + identity:FullName, FALSE)
            VAR factory := planner?:GetMethod("PlanDbEval", BindingFlags.Static | BindingFlags.NonPublic)
            IF factory != NULL
                RETURN (Func<Workarea, ICodeblock, LOGIC, DbEvalPlan>)factory:CreateDelegate(TYPEOF(Func<Workarea, ICodeblock, LOGIC, DbEvalPlan>))
            ENDIF
        CATCH ex AS Exception WHEN ex IS FileNotFoundException .OR. ex IS FileLoadException .OR. ;
            ex IS BadImageFormatException .OR. ex IS TypeLoadException .OR. ex IS ArgumentException
            RETURN NULL
        END TRY
        RETURN NULL
END CLASS

END NAMESPACE

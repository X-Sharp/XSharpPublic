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

    PRIVATE STATIC INITONLY provider := Resolve() AS Func<Workarea, ICodeblock, DbEvalPlan>

    INTERNAL STATIC METHOD Create(area AS Workarea, block AS ICodeblock) AS DbEvalPlan
        IF provider == NULL
            RETURN NULL
        ENDIF
        RETURN provider(area, block)

    PRIVATE STATIC METHOD Resolve() AS Func<Workarea, ICodeblock, DbEvalPlan>
        TRY
            VAR identity := TYPEOF(Workarea):Assembly:GetName()
            identity:Name := "XSharp.Data"
            VAR planner := Type.GetType("XSharp.Data.Query.XBasePredicateOptimizer, " + identity:FullName, FALSE)
            VAR factory := planner?:GetMethod("PlanDbEval", BindingFlags.Static | BindingFlags.NonPublic)
            IF factory != NULL
                RETURN (Func<Workarea, ICodeblock, DbEvalPlan>)factory:CreateDelegate(TYPEOF(Func<Workarea, ICodeblock, DbEvalPlan>))
            ENDIF
        CATCH ex AS Exception WHEN ex IS FileNotFoundException .OR. ex IS FileLoadException .OR. ;
            ex IS BadImageFormatException .OR. ex IS TypeLoadException .OR. ex IS ArgumentException
            RETURN NULL
        END TRY
        RETURN NULL
END CLASS

END NAMESPACE

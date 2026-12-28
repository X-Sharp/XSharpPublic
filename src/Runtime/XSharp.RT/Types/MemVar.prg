//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System.Collections.Concurrent
USING System.Collections.Generic
USING System.Collections
USING System.Linq
USING System.Diagnostics
USING System.Text
USING System.Threading
USING XSharp.Internal

/// <exclude />
SEALED CLASS XSharp.Internal.LocalLayout
    INTERNAL PROPERTY Slots AS Dictionary<STRING, INT> AUTO GET PRIVATE SET

    INTERNAL CONSTRUCTOR(names AS STRING[])
        Slots := Dictionary<STRING, INT>{names:Length, StringComparer.OrdinalIgnoreCase}
        FOREACH VAR name IN names
            Slots:Add(name, Slots:Count)
        NEXT
        RETURN
END CLASS

// A frame belongs to one marked call. Only names and slot numbers are shared.
INTERNAL STRUCTURE XSharp.LocalFrame
    INTERNAL Accessor AS Func<INT, LOGIC, USUAL, USUAL>
    INTERNAL Slots AS Dictionary<STRING, INT>
    INTERNAL Writable AS LOGIC
    INTERNAL Overrides AS Dictionary<INT, USUAL>
    INTERNAL Snapshot AS ConcurrentDictionary<STRING, USUAL>
    INTERNAL Updated AS LOGIC
END STRUCTURE

// Class that holds the memvars for a certain level on the callstack
[DebuggerDisplay("{DebuggerDisplay(),nq}")];
INTERNAL CLASS XSharp.MemVarLevel
    INTERNAL PROPERTY Variables      AS ConcurrentDictionary<STRING, XSharp.MemVar> AUTO
    INTERNAL PROPERTY Locals         AS ConcurrentDictionary<STRING, USUAL>   AUTO
    INTERNAL PROPERTY Depth          AS INT     AUTO GET PRIVATE SET
    INTERNAL PROPERTY SystemLevel    AS LOGIC   AUTO GET PRIVATE SET
    PRIVATE PROPERTY DataSession    AS XSharp.RDD.DataSession AUTO
#ifdef DEBUG
    INTERNAL PROPERTY Stack          AS STRING  AUTO
#endif

    PRIVATE _localsUpdated AS LOGIC
    PRIVATE _frame AS XSharp.LocalFrame
    PRIVATE _frames AS Stack<XSharp.LocalFrame>
        // We mark MemvarLevels declared in the runtime with TRUE
    INTERNAL CONSTRUCTOR (nDepth AS INT, lSystem AS LOGIC)
        // Only the shared public level needs storage before its first insertion.
        IF nDepth == -1
            SELF:EnsureVariables()
        ENDIF
        Depth       := nDepth
        SystemLevel := lSystem
#ifdef DEBUG
        Stack       := System.Diagnostics.StackTrace{2,TRUE}:ToString()
        #endif
        DataSession := NULL
        RETURN

    PRIVATE METHOD EnsureVariables() AS VOID
        IF Variables == NULL
            Variables := ConcurrentDictionary<STRING, XSharp.MemVar>{StringComparer.OrdinalIgnoreCase}
        ENDIF
        RETURN

    INTERNAL METHOD Add(variable AS XSharp.MemVar) AS VOID
        SELF:EnsureVariables()
        variable:Level := SELF
        Variables:TryAdd(variable:Name, variable)
        RETURN

    INTERNAL METHOD ContainsKey(cName AS STRING) AS LOGIC
        RETURN SELF:TryGetValue(cName, OUT VAR _)

    INTERNAL METHOD TryGetValue(cName AS STRING, oMemVar OUT XSharp.MemVar) AS LOGIC
        oMemVar := NULL
        RETURN Variables != NULL .AND. Variables:TryGetValue(cName, OUT oMemVar)

    INTERNAL METHOD Remove(cName AS STRING) AS LOGIC
        RETURN Variables != NULL .AND. Variables:TryRemove(cName, OUT VAR _)

    INTERNAL PROPERTY SELF[Name AS STRING] AS XSharp.MemVar
    GET
        SELF:TryGetValue(Name, OUT VAR oMemVar)
        RETURN oMemVar
    END GET
    END PROPERTY

    INTERNAL PROPERTY Keys AS ICollection<STRING> GET Variables?:Keys ?? System.Array.Empty<STRING>()

    INTERNAL METHOD Clear() AS VOID STRICT
        Variables?:Clear()

    INTERNAL PROPERTY Count AS INT GET Variables?:Count ?? 0

    INTERNAL METHOD SetDataSession(oNewSession as XSharp.RDD.DataSession) AS VOID
        IF oNewSession != NULL
	        SELF:DataSession := XSharp.RuntimeState.SetDataSession(oNewSession)
        END IF
        RETURN

    INTERNAL METHOD RestoreDataSession() AS VOID
        IF SELF:DataSession != NULL
            XSharp.RuntimeState.SetDataSession(SELF:DataSession)
            SELF:DataSession := NULL
        ENDIF
        RETURN

#region Locals support
    INTERNAL METHOD EnterLocals(layout AS LocalLayout, accessor AS Func<INT, LOGIC, USUAL, USUAL>, writable AS LOGIC) AS VOID
        // A single call on an empty level needs no saved frame.
        IF _frame:Accessor != NULL .OR. Locals != NULL
            IF _frames == NULL
                _frames := Stack<XSharp.LocalFrame>{}
            ENDIF
            _frame:Snapshot := Locals
            _frame:Updated := _localsUpdated
            _frames:Push(_frame)
            SELF:ClearLocals()
            _frame := XSharp.LocalFrame{}
        ENDIF
        _frame:Slots := layout:Slots
        _frame:Accessor := accessor
        _frame:Writable := writable
        RETURN

    INTERNAL METHOD ExitLocals() AS VOID
        IF _frames != NULL .AND. _frames:Count > 0
            _frame := _frames:Pop()
            Locals := _frame:Snapshot
            _localsUpdated := _frame:Updated
            _frame:Snapshot := NULL
        ELSE
            _frame := XSharp.LocalFrame{}
            SELF:ClearLocals()
        ENDIF
        RETURN

    PRIVATE METHOD FindSlot(name AS STRING, slot OUT INT) AS LOGIC
        slot := -1
        IF _frame:Slots == NULL
            RETURN FALSE
        ENDIF
        IF String.Equals(name, "THIS", StringComparison.OrdinalIgnoreCase)
            name := "SELF"
        ENDIF
        RETURN _frame:Slots:TryGetValue(name, OUT slot) .OR. ;
            (String.Equals(name, "SELF", StringComparison.OrdinalIgnoreCase) .AND. _frame:Slots:TryGetValue("_THIS", OUT slot))

    // A legacy snapshot published inside a live call takes precedence.
    INTERNAL METHOD UpdateLocal(cName AS STRING, uValue IN USUAL, slot AS INT) AS VOID
        IF slot >= 0
            IF _frame:Writable
                _frame:Accessor:Invoke(slot, TRUE, uValue)
            ELSE
                IF _frame:Overrides == NULL
                    _frame:Overrides := Dictionary<INT, USUAL>{}
                ENDIF
                _frame:Overrides[slot] := uValue
            ENDIF
            RETURN
        ENDIF
        SELF:SetLocal(cName, uValue)
        _localsUpdated  := TRUE
        RETURN
        // Set value for local
    INTERNAL METHOD SetLocal(cName AS STRING, uValue IN USUAL) AS VOID
        IF Locals == NULL
            Locals := ConcurrentDictionary<STRING, USUAL>{StringComparer.OrdinalIgnoreCase}
        ENDIF
        Locals[cName] := uValue    // overwrite variable if it already exists
        RETURN

        // Clear list of locals, reset updated flag
    INTERNAL METHOD ClearLocals() AS VOID
        Locals          := NULL
        _localsUpdated  := FALSE
        RETURN

        // find local and value returns TRUE when found (value could also be NIL !)
    INTERNAL METHOD FindLocal(cName AS STRING, uValue OUT USUAL, slot OUT INT, readValue AS LOGIC) AS LOGIC
        slot := -1 // A snapshot has no live slot.
        uValue := NIL
        IF Locals != NULL
            IF String.Equals(cName, "THIS", StringComparison.OrdinalIgnoreCase)
                cName := "SELF"
            ENDIF
            IF Locals:TryGetValue(cName, OUT uValue) .OR. ;
                (String.Equals(cName, "SELF", StringComparison.OrdinalIgnoreCase) .AND. Locals:TryGetValue("_this", OUT uValue))
                RETURN TRUE
            ENDIF
        ENDIF
        IF !SELF:FindSlot(cName, OUT slot)
            RETURN FALSE
        ENDIF
        IF readValue .AND. (_frame:Overrides == NULL .OR. !_frame:Overrides:TryGetValue(slot, OUT uValue))
            uValue := _frame:Accessor:Invoke(slot, FALSE, NIL)
        ENDIF
        RETURN TRUE

        // Get local or NIL
    INTERNAL METHOD GetLocal(cName AS STRING) AS USUAL
        IF Locals != NULL .AND. Locals:TryGetValue(cName, OUT VAR ret)
            RETURN ret
        ENDIF
        RETURN NIL

    INTERNAL PROPERTY LocalsUpdated AS LOGIC GET _localsUpdated
    // The legacy cleanup protocol must see only snapshots, even inside a live call.
    INTERNAL PROPERTY HasLocals     AS LOGIC GET Locals?:Count > 0
#endregion
    INTERNAL METHOD DebuggerDisplay() AS STRING
        IF Depth == -1
            RETURN "Public collection"
        ENDIF
        RETURN "Memvar collection for Level: "+ Depth:ToString()+", defined in " + IIF(SystemLevel, "Runtime","Usercode")

END CLASS


/// <include file="XSharp.RT.Docs.xml" path="doc/MemVar/*" />
[DebuggerDisplay("Memvar: {Name,nq}: {Value}")];
PUBLIC CLASS XSharp.MemVar
/// <include file="XSharp.RT.Docs.xml" path="doc/MemVar.Getter/*" />
DELEGATE Getter(name AS STRING) AS USUAL
/// <include file="XSharp.RT.Docs.xml" path="doc/MemVar.Putter/*" />
DELEGATE Putter(name AS STRING, @@value AS USUAL) AS USUAL

INTERNAL CLASS MemVarThreadInfo
    INTERNAL Levels AS Stack <MemVarLevel>
    INTERNAL Depth  AS INT
    // This marks the levels with a "Is System" flag, so System Levels can access locals from outside of system
    // we do not keep this in the Levels stack because the stack entries may not be created in time.
    INTERNAL _isSystem AS BitArray

    INTERNAL PROPERTY IsSystem AS LOGIC
    SET
        // No locals on the Public Level !
        IF Depth > 0
            IF Depth > _isSystem:Length
                _isSystem:Length := Depth+32
            ENDIF
            _isSystem:@@Set(Depth-1, VALUE)
        ENDIF
    END SET
    GET
        IF Depth > 0
            IF Depth > _isSystem:Length
                _isSystem:Length := Depth+32
            ENDIF
            RETURN _isSystem:@@Get(Depth-1)
        ENDIF
        // Public Level
        RETURN FALSE
    END GET
    END PROPERTY

    INTERNAL CONSTRUCTOR()
        Levels       := Stack <MemVarLevel>{32}
        Depth        := 1
        _isSystem    := BitArray{32}
        RETURN

END CLASS

// Static fields that monitor all memvars
PRIVATE STATIC Publics  AS MemVarLevel

// Stack local privates with initializer and property to access the current stacks privates
PRIVATE STATIC ThreadList := ThreadLocal< MemVarThreadInfo >{ {=> MemVarThreadInfo{} }}  AS ThreadLocal< MemVarThreadInfo >
    PRIVATE STATIC PROPERTY Info            AS MemVarThreadInfo          GET ThreadList:Value
    PRIVATE STATIC PROPERTY MemVarLevels    AS Stack <MemVarLevel>       GET Info:Levels
    PRIVATE STATIC PROPERTY Depth           AS INT GET Info:Depth        SET Info:Depth := VALUE
    PRIVATE STATIC PROPERTY Current         AS MemVarLevel GET IIF (MemVarLevels:Count > 0, MemVarLevels:Peek(), NULL)
    PRIVATE STATIC PROPERTY IsSystem        AS LOGIC GET Info:IsSystem   SET Info:IsSystem := VALUE


        // for the enumeration.
        PRIVATE STATIC _PrivatesEnum AS IEnumerator<STRING>
        PRIVATE STATIC _PublicsEnum  AS IEnumerator<STRING>


#region Debugger Functions
        // These names are used by the Debugger MemVar window
        // if you change them then also change them in MemvarsWindow.prg

    /// <exclude />
    STATIC METHOD DbgPublicsFirst() AS STRING
        RETURN PublicsFirst()
    /// <exclude />
    STATIC METHOD DbgPublicsNext() AS STRING
        RETURN PublicsNext()


    /// <exclude />
    STATIC METHOD DbgPrivatesFirst() AS STRING
        RETURN PrivatesFirst()
    /// <exclude />
    STATIC METHOD DbgPrivatesNext() AS STRING
        RETURN PrivatesNext()


    /// <exclude />
    STATIC METHOD DbgGetVar(cName as STRING) AS USUAL
        RETURN GetSafe(cName)

#endregion

    STATIC CONSTRUCTOR()
        Publics  		:= MemVarLevel{-1,TRUE}
        _PrivatesEnum 	:= NULL
        _PublicsEnum  	:= NULL
        Depth           := 0
        Initialize()

    PUBLIC STATIC METHOD Initialize() AS VOID
        MemVar.Get      := _Get
        MemVar.Put      := _Put
        MemVar.GetSafe  := _GetSafe

        // Instance fields
    /// <include file="XSharp.RT.Docs.xml" path="doc/MemVar.Name/*" />
    PUBLIC PROPERTY Name 	AS STRING AUTO
    /// <include file="XSharp.RT.Docs.xml" path="doc/MemVar.Value/*" />
    PUBLIC PROPERTY @@Value AS USUAL AUTO
        INTERNAL Level	AS MemVarLevel
    CONSTRUCTOR (cName AS STRING, uValue IN USUAL)
        SELF:Name := cName:ToUpper()
        SELF:Value := uValue
        RETURN
#region Privates
    /// <exclude />
    STATIC INTERNAL METHOD InitPrivates(lFromSystem AS LOGIC) AS INT
        // Initialize privates for a new function/method
        // returns # of levels available after initialization
        Depth 	+= 1
        IsSystem := lFromSystem
        RETURN Depth

    STATIC INTERNAL METHOD InitPrivates(oOwner as OBJECT) AS INT
        var result := InitPrivates(FALSE)
        if oOwner is IDataSession var oSession
            var currentLevel := CheckCurrent()
            currentLevel:SetDataSession(oSession:DataSession)
        ENDIF
        return result

    /// <exclude />
    STATIC INTERNAL METHOD CheckCurrent() AS MemVarLevel
        VAR state := Info
        VAR levels := state:Levels
        IF levels:Count > 0
            VAR top := levels:Peek()
            IF top:Depth >= state:Depth
                RETURN top
            ENDIF
        ENDIF
        VAR level := MemVarLevel{state:Depth, state:IsSystem}
        levels:Push(level)
        RETURN level


    /// <include file="XSharp.RT.Docs.xml" path="doc/MemVar.ReleasePrivates/*" />
    STATIC METHOD ReleasePrivates(nLevel AS INT) AS LOGIC
        // An unused scope has no level. Leave any enclosing session in place.
        VAR state := Info
        VAR levels := state:Levels
        DO WHILE levels:Count > 0 .AND. levels:Peek():Depth >= nLevel
            levels:Pop():RestoreDataSession()
        ENDDO
        state:Depth--
        RETURN TRUE


    /// <include file="XSharp.RT.Docs.xml" path="doc/MemVar.GetHigherLevelPrivate/*" />
    STATIC METHOD GetHigherLevelPrivate(name AS STRING) AS XSharp.MemVar
        FOREACH VAR previous IN MemVarLevels
            IF previous!= Current .AND. previous:TryGetValue(name, OUT VAR oMemVar)
                RETURN oMemVar
            ENDIF
        NEXT
        RETURN NULL

    /// <include file="XSharp.RT.Docs.xml" path="doc/MemVar.PrivatePut/*" />
    STATIC METHOD PrivatePut(name AS STRING, uValue IN USUAL) AS LOGIC
        VAR current := CheckCurrent()
        LOCAL oMemVar AS XSharp.MemVar
        IF current != NULL .AND. current:TryGetValue(name, OUT oMemVar)
            oMemVar:Value := uValue
            RETURN TRUE
        ENDIF
        oMemVar := GetHigherLevelPrivate(name)
        IF oMemVar != NULL
            oMemVar:Value := uValue
            RETURN TRUE
        ENDIF
        RETURN FALSE


    /// <include file="XSharp.RT.Docs.xml" path="doc/MemVar.PrivateFind/*" />
    STATIC METHOD PrivateFind(name AS STRING) AS XSharp.MemVar
        VAR curr := CheckCurrent()
        IF curr != NULL .AND. curr:TryGetValue(name, OUT VAR oMemVar)
            RETURN oMemVar
        ENDIF
        RETURN GetHigherLevelPrivate(name)

    /// <include file="XSharp.RT.Docs.xml" path="doc/MemVar.Release/*" />
    STATIC METHOD Release(cName AS STRING) AS VOID
        // release variable
        VAR oMemVar := PrivateFind(cName)
        VAR wasLocal := FALSE
        IF oMemVar == NULL
            oMemVar := PublicFind(cName)
            IF oMemVar != NULL
                Publics:Remove(oMemVar:Name)
            ELSEIF LocalFind(cName, OUT VAR _ , OUT VAR oLevel, OUT VAR slot, FALSE)
                wasLocal := TRUE
                oLevel:UpdateLocal(cName, NIL, slot)
            ENDIF
        ELSE
            LOCAL oLevel AS MemVarLevel
            oLevel := oMemVar:Level
            oLevel:Remove(oMemVar:Name)
        ENDIF
        IF oMemVar != NULL
            oMemVar:Value := NIL
        ELSEIF ! wasLocal
            THROW Exception{i"Variable {cName} does not exist"}
        ENDIF
        RETURN

    /// <exclude />
    STATIC PRIVATE METHOD _GetUniquePrivates(lCurrentOnly := FALSE AS LOGIC) AS List<STRING>
        VAR _TempPrivates := List<STRING>{}
        VAR curr := MemVarLevels:Peek()
        IF lCurrentOnly
            IF curr != NULL
                _TempPrivates:AddRange(Current:Keys)
            ENDIF
        ELSE
            FOREACH VAR previous IN MemVarLevels
                IF _TempPrivates:Count == 0
                    _TempPrivates:AddRange(previous:Keys)
                ELSE
                    FOREACH VAR key IN previous:Keys
                        IF !_TempPrivates:Contains(key)
                            _TempPrivates:Add(key)
                        ENDIF
                    NEXT
                ENDIF
            NEXT
        ENDIF
        RETURN _TempPrivates

    /// <include file="XSharp.RT.Docs.xml" path="doc/MemVar.PrivatesEnum/*" />
    STATIC METHOD PrivatesEnum(lCurrentOnly := FALSE AS LOGIC) AS IEnumerator<STRING>
        CheckCurrent()
        RETURN _GetUniquePrivates(lCurrentOnly):GetEnumerator()


    /// <include file="XSharp.RT.Docs.xml" path="doc/MemVar.PrivatesFirst/*" />
    STATIC METHOD PrivatesFirst(lCurrentOnly := FALSE AS LOGIC) AS STRING
        _PrivatesEnum := PrivatesEnum(lCurrentOnly)
        _PrivatesEnum:Reset()
        RETURN PrivatesNext()


    /// <include file="XSharp.RT.Docs.xml" path="doc/MemVar.PrivatesNext/*" />
    STATIC METHOD PrivatesNext() AS STRING
        IF _PrivatesEnum != NULL
            IF _PrivatesEnum:MoveNext()
                RETURN _PrivatesEnum:Current
            ENDIF
            _PrivatesEnum  := NULL
        ENDIF
        RETURN NULL_STRING


    /// <include file="XSharp.RT.Docs.xml" path="doc/MemVar.PrivatesCount/*" />
    STATIC METHOD PrivatesCount(lCurrentOnly := FALSE AS LOGIC) AS INT
        IF MemVarLevels:Count() == 0
            RETURN 0
        ENDIF
        RETURN _GetUniquePrivates(lCurrentOnly):Count



    /// <include file="XSharp.RT.Docs.xml" path="doc/MemVar.ReleaseAll/*" />
    STATIC METHOD ReleaseAll() AS VOID
        FOREACH VAR sym IN _GetUniquePrivates(FALSE)
            PrivatePut(sym, NIL)
        NEXT
        RETURN

#endregion

#region Locals

    INTERNAL STATIC METHOD GetHigherLevelLocal(name AS STRING, startDepth AS LONG, uValue OUT USUAL, level OUT MemVarLevel, slot OUT INT, readValue AS LOGIC) AS LOGIC
        // Check for locals declared one level up. We do not count Levels created in the runtime
        //
        uValue := NIL
        level  := NULL
        slot := -1
        FOREACH VAR previous IN MemVarLevels
            IF previous:Depth >= startDepth
                LOOP
            ENDIF
            IF previous:FindLocal(name, OUT uValue, OUT slot, readValue)
                level := previous
                RETURN TRUE
            ENDIF
            IF !previous:SystemLevel
                EXIT
            ENDIF
        NEXT
        RETURN FALSE


    INTERNAL STATIC METHOD LocalFind(name AS STRING, uValue OUT USUAL, level OUT MemVarLevel) AS LOGIC
        RETURN LocalFind(name, OUT uValue, OUT level, OUT VAR _, TRUE)

    PRIVATE STATIC METHOD LocalFind(name AS STRING, uValue OUT USUAL, level OUT MemVarLevel, slot OUT INT, readValue AS LOGIC) AS LOGIC
        level := NULL
        VAR current := CheckCurrent()
        IF current:FindLocal(name, OUT uValue, OUT slot, readValue)
            level := current
            RETURN TRUE
        ENDIF
        uValue := NIL
        IF ! current:SystemLevel
            RETURN FALSE
        ENDIF
        RETURN GetHigherLevelLocal(name, current:Depth, OUT uValue, OUT level, OUT slot, readValue)

    INTERNAL STATIC METHOD ClearLocals() AS VOID
        VAR current := CheckCurrent()
        IF current != NULL
            current:ClearLocals()
        ENDIF
        RETURN

    INTERNAL STATIC METHOD LocalsUpdated() AS LOGIC
        VAR current := CheckCurrent()
        IF current != NULL
            RETURN current:LocalsUpdated
        ENDIF
        RETURN FALSE

    INTERNAL STATIC METHOD HasLocals() AS LOGIC
        VAR current := CheckCurrent()
        IF current != NULL
            RETURN current:HasLocals
        ENDIF
        RETURN FALSE


    INTERNAL STATIC METHOD LocalPut(name AS STRING, uValue IN USUAL) AS VOID
        VAR current := CheckCurrent()
        IF current != NULL
            IF current:SystemLevel .AND. LocalFind(name, OUT VAR _, OUT VAR level, OUT VAR _, FALSE) .AND. level != current .AND. level:HasLocals
                level:SetLocal(name, uValue)
            ENDIF
            current:SetLocal(name, uValue)
        ENDIF
        RETURN

    INTERNAL STATIC METHOD LocalGet(name AS STRING) AS USUAL STRICT
        VAR curr := CheckCurrent()
        IF curr != NULL
            RETURN curr:GetLocal(name)
        ENDIF
        RETURN NIL


#endregion
#region Generic - Public and Private
    /// <include file="XSharp.RT.Docs.xml" path="doc/MemVar.Add/*" />
    STATIC METHOD Add(cName AS STRING, lPrivate AS LOGIC) AS VOID
        IF lPrivate
            VAR current := CheckCurrent()
            IF current != NULL .AND. !current:ContainsKey(cName)
                IF XSharp.RuntimeState.Dialect == XSharpDialect.FoxPro
                    current:Add(@@MemVar{cName,FALSE})
                ELSE
                    current:Add(@@MemVar{cName,NIL})
                ENDIF
            ENDIF
        ELSE
            BEGIN LOCK Publics
                IF !Publics:ContainsKey(cName)
                    VAR oMemVar := @@MemVar{cName,FALSE}        // publics are always initialized with FALSE
                    Publics:Add(oMemVar )
                ENDIF
            END LOCK
        ENDIF

    /// <include file="XSharp.RT.Docs.xml" path="doc/MemVar.Find/*" />
    STATIC METHOD Find(cName AS STRING) AS MemVar
        VAR oMemVar := PrivateFind(cName)
        IF oMemVar == NULL
            oMemVar := PublicFind(cName)
        ENDIF
        RETURN oMemVar

    /// <include file="XSharp.RT.Docs.xml" path="doc/MemVar.TryGet/*" />
    STATIC METHOD TryGet(cName AS STRING, uValue OUT USUAL) AS LOGIC
        // Local takes precedence over private
        IF LocalFind(cName, OUT uValue, OUT VAR _)
            RETURN TRUE
        ENDIF
        VAR oMemVar := Find(cName)
        IF oMemVar != NULL
            uValue := oMemVar:Value
            RETURN TRUE
        ENDIF
        RETURN FALSE

    /// <inheritdoc cref="M:XSharp.MemVar._GetSafe(System.String)"/>
    STATIC PUBLIC GetSafe AS Getter
    /// <include file="XSharp.RT.Docs.xml" path="doc/MemVar._GetSafe/*" />
    STATIC METHOD _GetSafe(cName AS STRING) AS USUAL
        // Local takes precedence over private
        IF LocalFind(cName, OUT VAR uValue, OUT VAR _)
            RETURN uValue
        ENDIF
        LOCAL oMemVar AS XSharp.MemVar
        // privates take precedence over publics
        oMemVar := Find(cName)
        IF oMemVar != NULL
            RETURN oMemVar:Value
        ENDIF
        RETURN NIL

    /// <inheritdoc cref="M:XSharp.MemVar._Get(System.String)"/>
    STATIC PUBLIC @@Get AS Getter
    /// <include file="XSharp.RT.Docs.xml" path="doc/MemVar._Get/*" />
    STATIC METHOD _Get(cName AS STRING) AS USUAL
        // Local takes precedence over private
        IF LocalFind(cName, OUT VAR uValue, OUT VAR _)
            RETURN uValue
        ENDIF
        LOCAL oMemVar AS XSharp.MemVar
        // privates take precedence over publics
        oMemVar := Find(cName)
        IF oMemVar != NULL
            RETURN oMemVar:Value
        ENDIF
        // VAR err := Error.VOError(EG_NOVAR,"MemVarGet",nameof(cName),1, <OBJECT>{cName})
        // THROW err
        VAR err := Error{EG_NOVAR, nameof(cName), ErrString(EG_NOVAR) + ": " + cName}
        err:FuncSym := "MemVarGet"
        err:ArgNum := 1
        err:Args := <OBJECT>{cName}
        THROW err
    /// <inheritdoc cref="M:XSharp.MemVar._Put(System.String,XSharp.__Usual)"/>
    STATIC PUBLIC Put AS Putter
    /// <include file="XSharp.RT.Docs.xml" path="doc/MemVar._Put/*" />
    STATIC METHOD _Put(cName AS STRING, uValue AS USUAL) AS USUAL
        // Local takes precedence over private
        IF LocalFind(cName, OUT VAR _, OUT VAR level, OUT VAR slot, FALSE)
            level:UpdateLocal(cName, uValue, slot)
            RETURN uValue
        ENDIF
        LOCAL oMemVar AS XSharp.MemVar
        // assign to existing memvar first
        // privates take precedence over publics ?
        oMemVar := Find(cName)
        IF oMemVar != NULL
            BEGIN LOCK oMemVar
                oMemVar:Value := uValue
            END LOCK
        ELSE
            // memvar does not exist, then add it at the current level
            VAR current := CheckCurrent()
            IF current != NULL
                current:Add(@@MemVar{cName,uValue})
            ENDIF
        ENDIF
        RETURN uValue

    /// <include file="XSharp.RT.Docs.xml" path="doc/MemVar.ClearAll/*" />
    STATIC METHOD ClearAll() AS VOID
        // Does not clear the privates stack levels
        BEGIN LOCK Publics
            Publics:Clear()
        END LOCK
        FOREACH VAR level IN MemVarLevels
            level:Clear()
        NEXT

    /// <include file="XSharp.RT.Docs.xml" path="doc/MemVar.Clear/*" />
    STATIC METHOD Clear(cName AS STRING) AS LOGIC
        VAR oMemVar := Find(cName)
        IF oMemVar != NULL
            oMemVar:Value := NIL
        ELSE
            THROW Exception{"Variable "+cName+" does not exist"}
        ENDIF
        RETURN TRUE

#endregion

#region Publics


    /// <include file="XSharp.RT.Docs.xml" path="doc/MemVar.PublicFind/*" />
    STATIC METHOD PublicFind(cName AS STRING) AS XSharp.MemVar
        BEGIN LOCK Publics
            IF Publics:TryGetValue(cName, OUT VAR oMemVar)
                RETURN oMemVar
            ENDIF
        END LOCK
        RETURN NULL


    /// <include file="XSharp.RT.Docs.xml" path="doc/MemVar.PublicPut/*" />
    STATIC METHOD PublicPut(cName AS STRING, uValue IN USUAL) AS LOGIC
        VAR oMemVar := PublicFind(cName)
        IF oMemVar != NULL
            BEGIN LOCK oMemVar
                oMemVar:Value := uValue
            END LOCK
            RETURN TRUE
        ENDIF
        RETURN FALSE

    /// <include file="XSharp.RT.Docs.xml" path="doc/MemVar.PublicsEnum/*" />
    STATIC METHOD PublicsEnum() AS IEnumerator<STRING>
        BEGIN LOCK Publics
            RETURN Publics:Keys:GetEnumerator()
        END LOCK


    /// <include file="XSharp.RT.Docs.xml" path="doc/MemVar.PublicsFirst/*" />
    STATIC METHOD PublicsFirst() AS STRING
        _PublicsEnum := PublicsEnum()
        _PublicsEnum:Reset()
        RETURN PublicsNext()

    /// <include file="XSharp.RT.Docs.xml" path="doc/MemVar.PublicsNext/*" />
    STATIC METHOD PublicsNext() AS STRING
        IF _PublicsEnum != NULL
            IF _PublicsEnum:MoveNext()
                RETURN _PublicsEnum:Current
            ENDIF
            _PublicsEnum := NULL
        ENDIF
        RETURN NULL_STRING

    /// <include file="XSharp.RT.Docs.xml" path="doc/MemVar.PublicsCount/*" />
    STATIC METHOD PublicsCount() AS INT
        BEGIN LOCK Publics
            RETURN Publics:Count
        END LOCK

#endregion
END CLASS

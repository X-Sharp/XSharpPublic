USING System
USING System.Collections.Generic
USING System.Text
USING System.Xml.Serialization
USING System.Linq

BEGIN NAMESPACE VFPXPorterLib

	/// <summary>
	/// The SCXVCXItem class : The Form design and attached event.
	/// </summary>
	CLASS SCXVCXItem INHERIT BaseItem

		/// <summary>
		/// A list of User-Defined elements : Properties and Procedures (Methods)
		/// </summary>
		PROPERTY UserDefItems AS List<UserDefinition> AUTO

		PROPERTY IsContainer AS LOGIC AUTO
		PROPERTY IsTopLevel AS LOGIC AUTO

		PROPERTY AddToControls AS LOGIC AUTO

		PROPERTY PageFrameSubclassName AS STRING AUTO

		/// <summary>
		/// When this item is a Form that is a member of a FormSet, the generated
		/// class name of that owning FormSet (empty otherwise).
		/// </summary>
		PROPERTY FormSetClassName AS STRING AUTO

		/// <summary>
		/// Default Constructor
		/// </summary>
		CONSTRUCTOR()
			SUPER()
			SELF:UserDefItems := List<UserDefinition>{}

		/// <summary>
		/// Copy Constructor
		/// </summary>
		CONSTRUCTOR( itemToCopy AS BaseItem )
			SUPER( itemToCopy )
			// This Class Attributes...
			SELF:UserDefItems := List<UserDefinition>{}
			// Do we have some UserDefined Items ?
			IF itemToCopy IS SCXVCXItem
				VAR oneItem := (SCXVCXItem) itemToCopy
				SELF:IsContainer := oneItem:IsContainer
				SELF:IsTopLevel := oneItem:IsTopLevel
				SELF:AddToControls := oneItem:AddToControls
				SELF:PageFrameSubclassName := oneItem:PageFrameSubclassName
				SELF:FormSetClassName := oneItem:FormSetClassName
				// Copy the User Defined Items
				FOREACH VAR userDef IN oneItem:UserDefItems
					SELF:UserDefItems:Add( UserDefinition{ userDef } )
				NEXT
			ENDIF
			RETURN

		/// <summary>
		/// DBF Reading Constructor
		/// </summary>
		CONSTRUCTOR( lFillWithDB AS LOGIC )
			SUPER( lFillWithDB )
			SELF:InitPropertiesDict( SELF:PROPERTIES )
			SELF:UserDefItems := List<UserDefinition>{}


		/// <summary>
		/// Initialize the dictionary of Properties
		/// <param name="cTextBlock">
		/// A text block containing lines, each one with "propname=value"
		/// </param>
		/// </summary>
		METHOD InitPropertiesDict( cTextBlock AS STRING ) AS VOID
			FOREACH VAR prop IN SCXVCXItem.ParsePropertiesMemo( cTextBlock )
				IF SELF:PropertiesDict:ContainsKey( prop:Key )
					// Keep the last value, but say so: a duplicate must not lose the whole file
					XPorterLogger.Instance:Warning( "InitPropertiesDict: property '" + prop:Key + "' defined twice in '" + SELF:Name + "'; the last value is kept" )
				ENDIF
				SELF:PropertiesDict[ prop:Key ] := IIF( String.IsNullOrEmpty( prop:Value ), "Nil", prop:Value )
			NEXT

		/// <summary>
		/// Split a VFP PROPERTIES memo into (name, value) pairs, in order.
		/// </summary>
		/// <remarks>
		/// Each property is a line "name = value". A value too long for one line (more than 255
		/// characters, or containing line breaks, e.g. the _MemberData XML) is stored by VFP as
		/// "name = " + 517 x CHR(1) + its length on 8 characters + the value itself; such a value is
		/// read using the length, so its own line breaks are kept and not taken for other properties.
		/// </remarks>
		/// <param name="cTextBlock">The PROPERTIES memo.</param>
		PUBLIC STATIC METHOD ParsePropertiesMemo( cTextBlock AS STRING ) AS List<KeyValuePair<STRING, STRING>>
			VAR result := List<KeyValuePair<STRING, STRING>>{}
			IF String.IsNullOrEmpty( cTextBlock )
				RETURN result
			ENDIF
			LOCAL pos := 0 AS INT
			VAR len := cTextBlock:Length
			DO WHILE pos < len
				// Skip line breaks between properties
				IF cTextBlock[pos] == c'\r' .OR. cTextBlock[pos] == c'\n'
					pos++
					LOOP
				ENDIF
				VAR eol := cTextBlock:IndexOfAny( <CHAR>{ c'\r', c'\n' }, pos )
				IF eol < 0
					eol := len
				ENDIF
				VAR eqPos := cTextBlock:IndexOf( c'=', pos, eol - pos )
				IF eqPos < 0
					pos := eol
					LOOP
				ENDIF
				VAR propName := cTextBlock:Substring( pos, eqPos - pos ):Trim()
				// Value start, after the blanks following "="
				VAR valueStart := eqPos + 1
				DO WHILE valueStart < eol .AND. cTextBlock[valueStart] == c' '
					valueStart++
				ENDDO
				LOCAL longLength := -1 AS INT
				IF valueStart + LongValueMarkerLength + 8 <= len .AND. cTextBlock[valueStart] == LongValueMarker
					VAR markers := 0
					DO WHILE markers < LongValueMarkerLength .AND. cTextBlock[valueStart + markers] == LongValueMarker
						markers++
					ENDDO
					IF markers == LongValueMarkerLength
						Int32.TryParse( cTextBlock:Substring( valueStart + markers, 8 ):Trim(), OUT longLength )
					ENDIF
				ENDIF
				IF longLength >= 0
					VAR dataStart := valueStart + LongValueMarkerLength + 8
					longLength := Math.Min( longLength, len - dataStart )
					result:Add( KeyValuePair<STRING, STRING>{ propName, cTextBlock:Substring( dataStart, longLength ) } )
					pos := dataStart + longLength
				ELSE
					result:Add( KeyValuePair<STRING, STRING>{ propName, cTextBlock:Substring( eqPos + 1, eol - eqPos - 1 ):Trim() } )
					pos := eol
				ENDIF
			ENDDO
			RETURN result

		// VFP long property value: "name = " + 517 x CHR(1) + length (8 chars) + value
		PRIVATE CONST LongValueMarker := c'\x01' AS CHAR
		PRIVATE CONST LongValueMarkerLength := 517 AS INT

		/// <summary>
		/// Add to the List of Properties some special ones, like _currentobject_ as SELF
		/// </summary>
		/// <param name="ConversionList"></param>
		/// <param name="asChild"></param>
	PROTECTED METHOD AddSpecialProperties( ConversionList AS Dictionary<STRING,STRING>, asChild := FALSE AS LOGIC ) AS VOID
		//
		IF String.IsNullOrEmpty(SELF:Name)
			XPorterLogger.Instance:Error("AddSpecialProperties: Item has no Name, cannot add special properties")
			RETURN
		ENDIF
		TRY
			// Checking if we are in the Form (We should check if we are a parent..??)
			//IF (String.Compare( SELF:BaseClassName, "form", TRUE ) == 0 )
			IF !asChild
				ConversionList:Add( "_currentobject_", "SELF" )
			ELSE
				ConversionList:Add( "_currentobject_", "SELF:" + SELF:Name )
			ENDIF
        CATCH
            XPorterLogger.Instance:Verbose("AddSpecialProperties: '_currentobject_' property already exists in conversion list for item: " + SELF:Name)
		END TRY

		/// <summary>
		/// Convert the dictionary of Properties, applying all replacement rules.
		/// - place-holders between markers will be replaced by their content value
		/// - properties with ?? with have Quotes if needed
		/// </summary>
		/// <param name="ConversionList">A dictionnary of conversion "rules"</param>
		METHOD ConvertProperties( ConversionList AS Dictionary<STRING,STRING>, defaultValues AS Dictionary<STRING,STRING>, asChild := FALSE AS LOGIC ) AS VOID
			// TODO : Maybe rewrite this method, because currently having a replacement (with "<@") cannot be used with "^xx99" rules
			// Get the Current PropList
			LOCAL propList AS SerializableDictionary<STRING,STRING>
			LOCAL prop AS STRING
			// Get the current the Properties List : The "real"/"current" Properties list Key->Value
			propList := SELF:PropertiesDict
			// Add Special Properties ( CurrentObject, .... )
			SELF:AddSpecialProperties( propList, asChild )
			//  Create a new "empty" Properties list
			SELF:PropertiesDict := SerializableDictionary<STRING,STRING>{StringComparer.InvariantCultureIgnoreCase}
			// Get one Rule and Convert
			FOREACH conversion AS KeyValuePair<STRING, STRING> IN ConversionList
				// We need to replace something
				IF conversion:Value:Contains("<@" )
					LOCAL newProp := conversion:Value AS STRING
					// Create a list of Element to replace
					VAR tokenList := SELF:BuildTokenList( newProp )
					VAR Found := FALSE
					// Search the item in the List of existing Properties
					FOREACH token AS STRING IN tokenList
						IF propList:ContainsKey( token )
							// Get the value of this "Fox" Property
							VAR data := propList:Item[ token ]
							// and put that value at the replaceable position
							// If newProp start with a quotation mark, and Data contains a quotation mark, remove it from newProp
							IF data:Contains(e"\"")
								IF newProp:StartsWith(e"\"") .AND. newProp:EndsWith(e"\"")
									// Remove the quote
									newProp := newProp:Substring(1)
									newProp := newProp:Substring(0,newProp:Length-1)
								ENDIF
							ENDIF
							newProp := SELF:ReplaceCaseInsensitive( newProp, "<@"+token+"@>", data)
							Found := TRUE
						ENDIF
					NEXT
					// Sorry, we are missing informations
					IF newProp:Contains("<@" )
						// But we had at least one, so get others from the Default Values
						IF Found
							// Recreate the TokenList for missing items
							tokenList := SELF:BuildTokenList( newProp )
							Found := FALSE
							FOREACH token AS STRING IN tokenList
								IF defaultValues:ContainsKey( token )
									// Get the value of this "Fox" Property
									VAR data := defaultValues:Item[ token ]
									// and put that value at the replaceable position
									newProp := SELF:ReplaceCaseInsensitive( newProp, "<@"+token+"@>", data)
									Found := TRUE
								ENDIF
							NEXT
							// Still missing ?
							IF newProp:Contains("<@" )
								// Forget it
								VAR remaining := SELF:BuildTokenList( newProp )
								XPorterLogger.Instance:Warning("ConvertProperties: Property '" + conversion:Key + "' has unresolved tokens: " + ;
									String.Join(", ", remaining:Select({t => "<@" + t + "@>"})))
								Found := FALSE
							ENDIF
						ELSE
							// No tokens found in propList or defaultValues - discard silently
							VAR unresolved := SELF:BuildTokenList( newProp )
							XPorterLogger.Instance:Verbose("ConvertProperties: Property '" + conversion:Key + "' missing all required tokens: " + ;
								String.Join(", ", unresolved:Select({t => "<@" + t + "@>"})))
							Found := FALSE
						ENDIF
					ENDIF
					IF Found
						// Create a new Property after replacing the elements
						// If the new prop start with a double Question Mark, we must check that the result is a string with quotation marks
						VAR qmOpen := newProp:IndexOf("??")
						VAR qmClose := newProp:LastIndexOf("??")
						IF (qmOpen > -1) .AND. (qmOpen != qmClose)
							VAR prefix := newProp:Substring(0, qmOpen)
							VAR postfix := newProp:Substring(qmClose+2)
							// Extract the newProp
							newProp := newProp:Substring(qmOpen+2, qmClose-(qmOpen+2))
							// Quotation Mark inside ?
							IF newProp:IndexOf('"') == -1
								newProp := e"\"" + newProp + e"\""
							ENDIF
							newProp := prefix + newProp + postfix
						ENDIF
						propList:Item[ conversion:Key ] := newProp
					ENDIF
				ELSE
					VAR conversionKey := conversion:Key
					VAR forceUsual := false
					// Hot!! Hot!!
					// We don't want to change the Property or its value, we just want to cast it to Usual
					IF conversion:Key:StartsWith("!")
						// Remove the !
						conversionKey := conversionKey:Substring(1)
						forceUsual := true
					ENDIF
					// Just a simple one-to-one property replacement
					IF propList:ContainsKey( conversionKey )
						// Skip user-defined properties — PropRules must not rewrite them
						IF SELF:UserDefItems != NULL .AND. SELF:UserDefItems:Find({ x => String.Compare(x:Name, conversionKey, TRUE) == 0 }) != NULL
							LOOP
						ENDIF
						// For this element, retrieve the current FoxPro value
						prop := propList:Item[ conversionKey ]
						// Remove the current "Fox" Property
						propList:Remove( conversionKey )
						// If conversion:Value is Empty, remove the FoxPro one
						// Don't add the special properties (Like _CurrentObject)
						IF !String.IsNullOrEmpty( conversion:Value ) .AND. !conversion:Value:StartsWith("_")
							// and replace with the "new" Property
							// Special mark : Add Quotes only if needed
							IF prop:StartsWith("??")
								prop := prop:Substring(2)
								IF prop:IndexOf('"') == -1
									prop := e"\"" + prop + e"\""
								ENDIF
							ENDIF
						//
						IF conversion:Value:EndsWith(")") .OR. conversion:Value:EndsWith("}")
							// Oh !! The Property has been replaced by a Constructor or Method Call !
							// Validate that the value looks like valid code
							IF !conversion:Value:Contains("(") .AND. conversion:Value:EndsWith(")")
								XPorterLogger.Instance:Warning("ConvertProperties: Constructor/method call missing opening paren: '" + conversion:Value + "'")
							ENDIF
							IF !conversion:Value:Contains("{") .AND. conversion:Value:EndsWith("}")
								XPorterLogger.Instance:Warning("ConvertProperties: Constructor missing opening brace: '" + conversion:Value + "'")
							ENDIF
							// Ok, recreate the Property, but set the "new" value
							propList:Add( conversionKey, conversion:Value )
						ELSE
								// We simply replace Key with the new one, and keep the actual value
								IF forceUsual
									propList:Add( "!"+conversion:Value, prop )
								ELSE
									propList:Add( conversion:Value, prop )
								ENDIF
							ENDIF
						ENDIF
					ELSEIF ( conversionKey:StartsWith("^") )
						// Special Prop!! Like Option1 => Option(1), so rule is ^Option99
						// Remove the ^
						VAR lookup := conversionKey:Substring(1)
						// Seach for 99
						VAR numberPos := lookup:IndexOf( "99" )
						IF ( numberPos > -1 )
							// So, lookup == Option
							lookup := lookup:Substring(0, numberPos)
						ENDIF
						// We may change some Keys....
						VAR modified := FALSE
						VAR newPropList := SerializableDictionary<STRING,STRING>{StringComparer.InvariantCultureIgnoreCase}
						// We will apply a "mask" to all properties matching
						FOREACH itemProp AS KeyValuePair<STRING, STRING> IN propList
							// Do we have a Property that starts with ...let's say Option
							IF ( itemProp:Key:StartsWith( lookup ) )
								VAR oneChar := ""
								// Check if we have a number after the lookup prop
								// To avoid mixing Option and Options (final s)
								oneChar := itemProp:Key:Substring( numberPos,1 )
								IF !Char.IsDigit( oneChar,0)
									// NaN... Keep the original
									newPropList:Add( itemProp:Key, itemProp:Value )
									LOOP
								ENDIF
								// Ok we have a number , how long is it ?
								VAR number := ""
								VAR nPos := numberPos
								IF ( ( nPos > -1 ) && ( nPos < itemProp:Key:Length ) )
									REPEAT
										oneChar := itemProp:Key:Substring( nPos,1 )
										IF Char.IsDigit( oneChar,0)
											number += oneChar
											nPos++
										ELSE
											EXIT
										ENDIF
									UNTIL ( nPos < itemProp:Key:Length )
								ENDIF
								// So we have the prefix and the number, let says Option1
								VAR toReplace := lookup + number
								// Get the rule
								VAR newKey := conversion:Value
								// Seach for 99, and replace it with the Number
								nPos := newKey:IndexOf( "99" )
								IF ( nPos > -1 )
									newKey := newKey:Substring(0,nPos)+number+newKey:Substring(nPos+2)
								ENDIF
								newKey += itemProp:Key:Substring( toReplace:Length )
								//Ok, now Option1 has been turned to Option(1)
								newPropList:Add( newKey, itemProp:Value )
								modified := TRUE
							ELSE
								newPropList:Add( itemProp:Key, itemProp:Value )
							ENDIF
						NEXT
						IF modified
							propList := newPropList
						ENDIF
					ENDIF
				ENDIF
			NEXT
			// Second pass: apply PropRules to dotted child-property overrides (e.g. "Command1.Picture").
			// Handles: simple rename/removal, ForceUsual (!), and self-referential single-token templates
			// (quoting ??<@X@>??, function-call wrappers like VFPTools.ColorFromVFP(<@X@>), constructors).
			// Skipped: method-call rules (::/: prefix), multi-token templates, positional (Column(1).X) keys.
			VAR dotKeys := propList:Keys:Where({ k => k:IndexOf('.') > 0 }):ToList()
			IF dotKeys:Count > 0
				FOREACH VAR dotKey IN dotKeys
					VAR dotPos := dotKey:LastIndexOf('.')
					VAR dotPrefix := dotKey:Substring(0, dotPos + 1)   // "BTN_EXIT."
					VAR dotSuffix := dotKey:Substring(dotPos + 1)      // "Caption"
					// Skip positional/synthetic prefixes like "Column(1)." or "Button(1)."
					IF dotPrefix:IndexOfAny( <CHAR>{'(', ')', '[', ']'} ) >= 0
						LOOP
					ENDIF
					// Look for a matching rule for this suffix
					FOREACH convRule AS KeyValuePair<STRING, STRING> IN ConversionList
						IF convRule:Key:StartsWith("^")
							LOOP
						ENDIF
						VAR ruleKey := convRule:Key
						IF ruleKey:StartsWith("!")
							ruleKey := ruleKey:Substring(1)
						ENDIF
						IF String.Compare(ruleKey, dotSuffix, TRUE) != 0
							LOOP
						ENDIF
						// Method-call rules (::/: prefix) can't be emitted correctly for dotted keys — skip.
						IF convRule:Value:StartsWith(":")
							EXIT
						ENDIF
						// Self-referential single-token template: the rule value contains exactly one
						// <@X@> token and X matches the rule key. Examples:
						//   "??<@Picture@>??"              → adds quotes
						//   "VFPTools.ColorFromVFP(<@BorderColor@>)"  → function call wrapping value
						//   "System.Drawing.Icon{??<@Icon@>??}"       → constructor + quoting
						// These can all be resolved from the single dotted-property value.
						VAR selfRefToken := "<@" + ruleKey + "@>"
						VAR isSelfRef := convRule:Value:IndexOf(selfRefToken, StringComparison.InvariantCultureIgnoreCase) >= 0
						IF isSelfRef
							VAR checkRemaining := SELF:ReplaceCaseInsensitive(convRule:Value, selfRefToken, "")
							isSelfRef := checkRemaining:IndexOf("<@") < 0
						ENDIF
						// Skip non-self-referential templates and unrecognised complex expressions
						IF !isSelfRef .AND. ;
						   ( convRule:Value:Contains("<@") .OR. ;
						     ( convRule:Value:EndsWith(")") .AND. convRule:Value:Contains("(") ) .OR. ;
						     ( convRule:Value:EndsWith("}") .AND. convRule:Value:Contains("{") ) )
							EXIT
						ENDIF
						VAR dotVal := propList[dotKey]
						propList:Remove(dotKey)
						IF isSelfRef
							// Substitute the value into the template
							VAR templated := SELF:ReplaceCaseInsensitive(convRule:Value, selfRefToken, dotVal)
							// Apply ??...?? quoting if present around any part of the result
							VAR qOpen := templated:IndexOf("??")
							VAR qClose := templated:LastIndexOf("??")
							IF qOpen > -1 .AND. qOpen != qClose
								VAR tPrefix  := templated:Substring(0, qOpen)
								VAR tPostfix := templated:Substring(qClose + 2)
								VAR tInner   := templated:Substring(qOpen + 2, qClose - (qOpen + 2))
								IF tInner:IndexOf('"') == -1
									tInner := e"\"" + tInner + e"\""
								ENDIF
								templated := tPrefix + tInner + tPostfix
							ENDIF
							IF !propList:ContainsKey(dotKey)
								propList:Add(dotKey, templated)
							ENDIF
						ELSEIF !String.IsNullOrEmpty(convRule:Value)
							// Simple rename — propagate !forceUsual marker if present in value
							VAR ruleIsForce := convRule:Value:StartsWith("!")
							VAR newSuffix := IIF(ruleIsForce, convRule:Value:Substring(1), convRule:Value)
							VAR newDotKey := IIF(ruleIsForce, "!", "") + dotPrefix + newSuffix
							IF !propList:ContainsKey(newDotKey)
								propList:Add(newDotKey, dotVal)
							ENDIF
						ENDIF
						// Empty rule value → removal (don't re-add)
						EXIT
					NEXT
				NEXT
			ENDIF
			// After "conversion", the new Properties list is...
			SELF:PropertiesDict := propList
			RETURN

		/// <summary>
		/// Apply the Rules and Generate the code
		/// If the rules started by ::, turns the property to a method call
		/// If the rules started by :, turns the property to a method call with the ChildName if needed
		/// Else set the property (of the Child if needed) to the Value
		/// </summary>
		/// <param name="asChild">If the current Item is considered as a Child it will prefix calls by his name (we call this method from the owner/parent)</param>
		/// <param name="asLocal">The code is generated "as local", so no SELF: prefix</param>
		/// <param name="userDefMode"> 0:All Properties; 1:All but UserDef; 2:UserDef Only</param>
		/// <returns>The Generated Code</returns>
		METHOD ApplyPropertiesRules( asChild AS LOGIC, asLocal := FALSE AS LOGIC, userDefMode := 0 AS INT ) AS STRING
			VAR sb := StringBuilder{}
			// enumerate all properties
			// key : Name of the Property to generate
			// value : the value to generate (comes from FoxPro with or Without Convertion->ConvertProperties)
			FOREACH VAR prop IN SELF:PropertiesDict
				IF ( userDefMode == 1 )
					// All but no UserDef
					VAR userDef := SELF:UserDefItems:Find( { x => String.Compare( x:Name, prop:Key, TRUE ) == 0 } )
					IF userDef != NULL
						Loop
					ENDIF
				ELSEIF ( userDefMode == 2 )
					// Only UserDef
					VAR userDef := SELF:UserDefItems:Find( { x => String.Compare( x:Name, prop:Key, TRUE ) == 0 } )
					IF userDef == NULL
						Loop
					ENDIF
				ENDIF
				// Not a special internal property
				IF !prop:Key:StartsWith("_")
					IF !asLocal
						// Special Case, Method call
						sb:Append("SELF:")
					ENDIF
					// assign the Child if needed
					IF asChild
						sb:Append(SELF:Name)
						sb:Append(":")
					ENDIF
					IF prop:Value:StartsWith("::")
						// Replace the Property by a Method Call
						sb:Append(prop:Value:Substring(2))
					ELSEIF prop:Value:StartsWith(":")
						// Replace the Property by a Method Call, adding the name of the Child if needed
						sb:Append(prop:Value:Substring(1))
					ELSE
						VAR forceUsual := false
						VAR propKey := prop:Key
						// ForceUsual ??
						IF propKey:StartsWith("!")
							propKey := propKey:Substring(1)
							forceUsual := true
						ENDIF
						// Warning !! If we are processing a control placed on a container
						// the selector will be dot '.'; and the designer DONT LIKE THAT !!!!
						sb:Append(propKey:Replace( '.', ':' ))
						sb:Append(" := ")
						// HACK This is to Handle Value as USUAL and its assignment
						IF forceUsual
							sb:Append("__Usual{")
							var propValue := prop:Value
							IF propValue:StartsWith("{") .AND. propValue:EndsWith("}")
								// This is a Date !?
								sb:Append( "__Date" )
								// Add " after { & before }
								propValue := propValue:Insert(1,e"\"")
								propValue := propValue:Insert( propValue:Length-2,e"\"")
								sb:Append(propValue)
							ELSE
								sb:Append(propValue)
							ENDIF
							sb:Append("}")
						ELSE
							// =DTOT({}): {} is an empty date in VFP, an empty array in X#
							VAR valueLines := List<STRING>{ <STRING>{ prop:Value } }
							CodeConverter.ConvertEmptyDateLiterals( valueLines )
							sb:Append(valueLines[0])
						ENDIF
					ENDIF
					sb:Append(Environment.NewLine)
				ENDIF
			NEXT
			RETURN sb:ToString()

		/// <summary>
		/// Generate the EventHandlers create code
		/// </summary>
		/// <returns></returns>
        METHOD CreateEventHandlers( createChildsHandlers AS LOGIC, settings AS XPorterSettings  ) AS STRING
            //
			IF ( SELF:XPortedCode == NULL )
				RETURN ""
			ENDIF
			VAR instantiate := StringBuilder{}
			// Enumerate All CodeBlock that are attached to this Item
			FOREACH cdeBlock AS EventCode IN SELF:XPortedCode:Events
				// !!! WARNING !!! UserDef Code is also stored in XPortedCode:Events, don't Create EventHandlers for these
				IF cdeBlock:IsUserDef
					LOOP
				ENDIF
				IF !cdeBlock:IsHandled .AND. settings:GenerateOnlyHandledEvent
					XPorterLogger.Instance:Warning( "Ignored as an EventHandler : " + cdeBlock:EventName + " / " + cdeBlock:EventHandler)
					LOOP
				ENDIF
				// Looking only for Childs Item ?
				IF cdeBlock:IsChild == createChildsHandlers
					instantiate:Append("SELF")
					IF !SELF:IsTopLevel
						instantiate:Append(":")
						instantiate:Append(SELF:Name)
					ENDIF
					// If the EventName ends with "()", this is a Method Call
					IF cdeBlock:EventName:EndsWith("()")
						IF String.IsNullOrEmpty(cdeBlock:EventType)
							instantiate:Append("_")
							instantiate:Append(cdeBlock:EventName)
						ELSE
							instantiate:Append(":")
							instantiate:Append(cdeBlock:EventName:Substring(0, cdeBlock:EventName:Length -1 ))
							instantiate:Append(cdeBlock:EventType )
							instantiate:Append("{ SELF, ")
							instantiate:Append('"')
							instantiate:Append(cdeBlock:EventHandler )
							instantiate:Append('"')
							instantiate:Append(" } )")
						ENDIF
					ELSEIF cdeBlock:EventName:EndsWith("{}")
						instantiate:Append(":")
						instantiate:Append(cdeBlock:EventName:Substring(0, cdeBlock:EventName:Length -2 ))
						instantiate:Append(" := ")
						instantiate:Append(cdeBlock:EventType )
						instantiate:Append("{ SELF, ")
						instantiate:Append('"')
						instantiate:Append(cdeBlock:EventHandler )
						instantiate:Append('"')
						instantiate:Append(" }")
					ELSEIF cdeBlock:EventName:EndsWith(":=")
						instantiate:Append(":")
						instantiate:Append(cdeBlock:EventName:Substring(0, cdeBlock:EventName:Length -2 ))
						instantiate:Append(" := ")
						instantiate:Append('"')
						instantiate:Append(cdeBlock:EventHandler )
						instantiate:Append('"')
					ELSE
						instantiate:Append(":")
						//instantiate:Append(cdeBlock:EventName)
						// Warning !! If we are processing the event of a control placed on a container
						// the selector will be dot '.'; and the designer DONT LIKE THAT !!!!
						instantiate:Append(cdeBlock:EventName:Replace( '.', ':' ))
						// += System.EventHandler{ SELF, @exportButton_Click() }
						instantiate:Append(" += " )
						instantiate:Append( cdeBlock:EventType )
						instantiate:Append( "{ SELF, @")
						instantiate:Append(cdeBlock:EventHandler )
						instantiate:Append("() }")
					ENDIF
					instantiate:Append(Environment.NewLine)
				ENDIF
			NEXT
			RETURN instantiate:ToString()


		/// <summary>
		/// Convert the ClassName of the current SCXVCXItem, note that the FoxClassName is not altered here
		/// <param name="ConversionList">
		/// A dictionnary of conversion "rules" :
		///	Key : The VFP Classname
		/// Value : The new ClassName
		/// </param>
		/// </summary>
		METHOD ConvertClassName( ConversionList AS Dictionary<STRING,STRING[]> ) AS VOID
			// We know the Class ? Or the BaseClassName ?
			IF ConversionList:ContainsKey( SELF:ClassName ) // .OR. ConversionList:ContainsKey( SELF:BaseClassName )
				LOCAL data AS STRING[]
				IF ConversionList:ContainsKey( SELF:ClassName )
					// Convert a Fox ClassName to a .NET ClassName
					data := ConversionList:Item[ SELF:ClassName ]
					// Retrieve the corresponding ClassName to Use
					SELF:ClassName := data[1]
					// Is that a Container type ?
					SELF:IsContainer := ( String.Compare(data[2], "true", TRUE) == 0 )
					// Will be added to Controls ?
					SELF:AddToControls := ( String.Compare(data[3], "true", TRUE) == 0 )
				ENDIF
			ELSEIF ConversionList:ContainsKey( SELF:BaseClassName )
				LOCAL data AS STRING[]
				IF ConversionList:ContainsKey( SELF:BaseClassName )
					// Keep the Name, but look at these properties
					data := ConversionList:Item[ SELF:BaseClassName ]
					// Is that a Container type ?
					SELF:IsContainer := ( String.Compare(data[2], "true", TRUE) == 0 )
					// Will be added to Controls ?
					SELF:AddToControls := ( String.Compare(data[3], "true", TRUE) == 0 )
				ENDIF
			ENDIF

		/// <summary>
		/// Create a list of Tokens : Tokens are  enclosed by <@ and @>
		/// </summary>
		/// <param name="stringNTokens"></param>
		/// <returns></returns>
		PRIVATE METHOD BuildTokenList( stringNTokens AS STRING ) AS STRING[]
			LOCAL tempList AS List<STRING>
			tempList := List<STRING>{}
			DO WHILE stringNTokens:Contains("<@" )
				LOCAL startIndex := stringNTokens:IndexOf( "<@" ) AS INT
				LOCAL endIndex := stringNTokens:IndexOf( "@>") AS INT
				IF ( startIndex >=0 ) .AND. ( endIndex >= 0 )
					VAR token := stringNTokens:Substring( startIndex+2, endIndex - (startIndex + 2 ))
					tempList:Add( token )
					stringNTokens := stringNTokens:Substring( endIndex+2 )
				ELSE
					EXIT
				ENDIF
			ENDDO
			RETURN tempList:ToArray()

		/// <summary>
		/// Convert FoxEvent and FoxEventHandler to NetEvent and NetEventHandler.
		/// Enumerate the XPorted:Events objects as EventCode.
		/// For each whose EventCode:Name is a VFP EventName, set the EventCode:EventName to the .NET EventName.
		/// Then generate an EventCode:EventHandler with EventCode:Owner:Name + EventCode:EventName + rule PostFix (see param definition)
		/// <param name="rules">
		/// A dictionnary of conversion "rules" :
		///	Key : The VFP EventName
		/// Value : An array : The .NET EventName, and the PostFix of the EventHandler Prototype (Usually the Params et Return type)
		/// </param>
		/// </summary>
		METHOD ConvertEvents( eventRules AS Dictionary<STRING,STRING[]>, sttmnts AS List<String>, vfpElt AS Dictionary<STRING,STRING>, colorProps AS List<STRING>, settings AS XPorterSettings, aliasTypeCollisions AS List<STRING> ) AS VOID
			//
			IF ( SELF:XPortedCode == NULL )
				RETURN
			ENDIF
			//
			LOCAL converter AS CodeConverter
			converter := CodeConverter{settings:KeepOriginal, settings:ConvertThisObject, settings:ConvertStatement, settings:ConvertStatementOnlyIfLast, settings:ExpandWithEndWith, settings:ExpandElif, settings:DisableFunctionIf, settings:ExpandAbbreviations, settings:HoistLocals, settings:PrefixTypeNameFields }
			converter:Statements := sttmnts
			converter:VFPElements := vfpElt
			converter:ColorProperties := colorProps
			converter:AliasTypeCollisions := aliasTypeCollisions
			FOREACH cdeBlock AS EventCode IN SELF:XPortedCode:Events
				// The Event belongs to a FORM
				VAR formEvent := (String.Compare(cdeBlock:Owner:Owner:BaseClassName,"form",TRUE)==0)
				// If we are working on a control, that belongs to a container, that is placed inside a form
				// the cdeBlock:Name might be something like Command1.Click : So, the event is after the last selector (dot)
				VAR blockName := cdeBlock:Name
				VAR vfpEventName := cdeBlock:Name
				VAR selectorPos := cdeBlock:Name:LastIndexOf('.')
				IF selectorPos >= 0
					blockName := cdeBlock:Name:Substring(0, selectorPos+1)
					vfpEventName := cdeBlock:Name:Substring(selectorPos+1)
				ELSE
					blockName := String.Empty
				ENDIF
				// Search the FoxPro Event Name
				IF eventRules:ContainsKey( vfpEventName )
					cdeBlock:IsHandled := TRUE
					// For each FoxPro Event name (standard rule), we have an array :
					// 1 : The .NET EventName
					// 2 : Parameters of the .NET Event
					// 3 : The .NET EventHandler type
					// -> "Easy" Standard processing : Matching a VFP Event to a .NET Event
					// "VFP Event": [ "The .NET EventName", "Parameters of the .NET Event", "The .NET EventHandler type" ]
					// "InteractiveChange": [ "TextChanged", "(sender AS OBJECT, e AS System.EventArgs) AS VOID", "System.EventHandler" ],
					// -> VFP Event can receive various params :
					// We match to a "internal" method; this one will be called by .NET
					// and will reroute to VFP wit the right params
					// The .NET EventName is prefixed with Set_
					// "LostFocus": [ "Set_LostFocus()", "() AS USUAL CLIPPER", "VFPOverride" ],
					// ->
					// "Refresh": [ "VFPRefresh{}", "() AS USUAL CLIPPER", "VFPOverride" ],

					VAR data := eventRules:Item[ vfpEventName ]
					VAR evtType := "System.EventHandler"
					//
					IF data:Length >= 3 .AND. !String.IsNullOrEmpty( data[3] )
						evtType := data[3]
					ENDIF
					//xxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxx
					// Add .NET Informations
					cdeBlock:EventName := blockName + data[1]
					cdeBlock:EventType := evtType
					// Per default, Event in FORM are not prefixed... Not sure this is a good idea
					// Not in a FORM .OR. PrefixEvent is True
					IF !formEvent .OR. settings:PrefixEvent
						// Add the Name of the Control, or the Class Name for FORM
						cdeBlock:EventHandler := cdeBlock:Owner:Name + "_"
					ENDIF
					//
					IF cdeBlock:EventName:EndsWith("{}")
						cdeBlock:EventHandler += cdeBlock:EventName:Substring(0,cdeBlock:EventName:Length-2)
					ELSE
						LOCAL evtHandler AS STRING
						//
						IF settings:KeepFoxProEventName
							// Include sub-control block prefix so each sub-control gets a unique handler name
							// e.g. "Option2.Click" → evtHandler "Option2.Click" → after EnforceEventHandlerName → "Option2_Click"
							evtHandler := IIF(!String.IsNullOrEmpty(blockName), blockName + vfpEventName, vfpEventName)
						ELSE
							evtHandler := cdeBlock:EventName
							IF settings:RemoveSet .AND. evtHandler:StartsWith( "Set_", TRUE, System.Globalization.CultureInfo.InvariantCulture )
								evtHandler := cdeBlock:EventName:Substring(4)
							ENDIF
						ENDIF
						//
						cdeBlock:EventHandler += evtHandler
					ENDIF
					// Check that we don't have a "." (dot) in the Name
					SELF:EnforceEventHandlerName( cdeBlock )
					//
					cdeBlock:EventHandlerPrototype := cdeBlock:EventHandler
					IF data[2]:StartsWith( "(") .AND. cdeBlock:EventHandlerPrototype:EndsWith(")")
						cdeBlock:EventHandlerPrototype += data[2]:Substring(2)
					ELSE
						cdeBlock:EventHandlerPrototype += data[2]
					ENDIF
				ELSE
					// No convertion ? Try to keep the original, but prefix with the Control/Owner Name
					cdeBlock:EventName := vfpEventName
					cdeBlock:IsHandled := FALSE
					// and set with "System.EventHandler"
					cdeBlock:EventType := "System.EventHandler"
					// If we have a "(" in the Event Name, this is a METHOD call instead of an Event
					//VAR pos := cdeBlock:EventName:IndexOf("(")
					// Not in a FORM .OR. PrefixEvent is True
					IF !formEvent .OR. settings:PrefixEvent
						cdeBlock:EventHandler := cdeBlock:Owner:Name + "_"
					ENDIF
					VAR blockPrefixedName := IIF(!String.IsNullOrEmpty(blockName), blockName + cdeBlock:EventName, cdeBlock:EventName)
					VAR parenPos := blockPrefixedName:IndexOf("(")
					IF parenPos == -1
						cdeBlock:EventHandler += blockPrefixedName
					ELSE
						cdeBlock:EventHandler += blockPrefixedName:Substring(0, parenPos)
					ENDIF
					// Check that we don't have a "." (dot) in the Name
					SELF:EnforceEventHandlerName( cdeBlock )
					//
					cdeBlock:EventHandlerPrototype := cdeBlock:EventHandler + IIF( vfpEventName:EndsWith(")"), " AS USUAL", "() AS USUAL")
				ENDIF
				// Process Code to automatically convert some VFP Code to .NET Code : This, This.Parent, ThisForm
				converter:ProcessEvent( cdeBlock )
			NEXT
			RETURN

			// Check that we don't have a "." (dot) in the Name
		PRIVATE METHOD EnforceEventHandlerName( cdeBlock AS EventCode ) AS VOID
			IF cdeBlock:EventHandler:IndexOf('.') != -1
				cdeBlock:EventHandler := cdeBlock:EventHandler:Replace( '.', '_' )
				IF SELF:IsContainer
					cdeBlock:IsChild := TRUE
				ENDIF
			ENDIF


			// Should be an Extension Method, no ?
		/// <summary>
		/// Search and Replace a string by another string. Search is Case Insensitive.
		/// Throw an Exception if str/oldValue are NULL or Empty.
		/// Return the original if oldValue doesn't exist in the String.
		/// </summary>
		/// <param name="str">The original String.</param>
		/// <param name="oldValue">The value to replace</param>
		/// <param name="newValue">The new value to use as replacement</param>
		/// <returns>The new String after the replacement.</returns>
		PUBLIC METHOD ReplaceCaseInsensitive( str AS STRING, oldValue AS STRING, newValue AS STRING) AS STRING
			IF (str == NULL)
				THROW ArgumentNullException{nameof(str)}
			ENDIF
			IF (oldValue == NULL)
				THROW ArgumentNullException{nameof(oldValue)}
			ENDIF
			IF (oldValue.Length == 0)
				THROW ArgumentException{"String cannot be of zero length.", nameof(oldValue)}
			ENDIF
			//
			VAR position := str:IndexOf(oldValue, 0, StringComparison.OrdinalIgnoreCase)
			IF (position == -1)
				RETURN str
			ENDIF
			//
			VAR sb := StringBuilder{str.Length}
			VAR lastPosition := 0
			//
			REPEAT
				sb:Append(str, lastPosition, position - lastPosition)
				sb:Append(newValue)
				lastPosition := position + oldValue.Length
				position := str:IndexOf(oldValue, lastPosition, StringComparison.OrdinalIgnoreCase)
			UNTIL ( position == -1)
			//
			sb:Append(str, lastPosition, str.Length - lastPosition)
			RETURN sb:ToString()

	END CLASS





END NAMESPACE // FabVFPXPorter

# XSharp.Syntax.Ide JSON schema

This document is the contract between the C# model/writer (`IdeModel.cs`, `IdeJson.cs`) and the X# writer that dumps the
old parser's code model. Both writers must produce **byte-identical** output for the same data. The reference
implementation is `IdeJson.Write`; `XSharpSyntax.Tests/IdeFixtures/schema-sample.json` is a canonical example.

## 1. Text format (applies to every file)

- Encoding: UTF-8 without BOM. (`IdeJson.Write` writes to a `TextWriter`; the caller must use `new UTF8Encoding(false)`.)
- Line ending: `\n` only, never `\r\n`. The file ends with exactly one `\n` after the closing `}`.
- Indentation: 2 spaces per nesting level, no tabs, no trailing spaces.
- Layout: one member per line (`"name": value`), one array element per line. The separator `,` is written directly after
  the value, before the line break. There is exactly one space after each `:` and none before it.
- Empty array: `[]`. An object with no members (the empty `localsByEntity`, or any object whose members are all omitted, e.g. an
  `IdeBlockChild` with null keyword and token): `{}`. Both on the same line as the member name or array position.
- Objects with at least one member: `{`, newline, members at indent+1, newline, `}` at the current indent.
- Arrays: `[`, newline, elements at indent+1, newline, `]` at the current indent. Array elements that are strings are one per line too.

## 2. Values

- **Property names** are camelCase (first letter lower case), written in the **declaration order** given in section 4.
- **String properties**: omitted entirely when null **or empty**; a writer never emits `""` for a property, so null and
  empty serialize identically. Never write `null` anywhere. (Elements of string lists are written as they are, including `""`.)
  A string is written as `"` + escaped text + `"`. Escaping, applied to every UTF-16 code unit:

  | Character | Output |
  |---|---|
  | `"` (U+0022) | `\"` |
  | `\` (U+005C) | `\\` |
  | U+0008 | `\b` |
  | U+000C | `\f` |
  | U+000A | `\n` |
  | U+000D | `\r` |
  | U+0009 | `\t` |
  | any other U+0000..U+001F | `\u` + 4 **lower-case** hex digits, e.g. `\u0001`, `\u001f` |
  | everything else | written as is, **not escaped** |

  In particular `/`, `<`, `>`, `&`, `'`, `+`, DEL (U+007F), non-ASCII characters (`ä`, U+2028, ...) and lone surrogates
  are written literally (the output is UTF-8; a lone surrogate cannot be represented, so avoid it in data).
- **Integers**: decimal, culture-invariant, `-` for negative, no leading zeros or plus sign, e.g. `0`, `42`, `-1`.
- **Booleans**: always written, `true` or `false` (lower case).
- **Lists** (`List<T>`): always written, `[]` when empty. A list is never null in the model.
- **Nested objects** (`span`, `token`): omitted when null; otherwise written as an object.
- **Dictionary** `localsByEntity`: an object whose member names are the entity keys (escaped like any string).
  Members are written in **ordinal (UTF-16 code unit, case-sensitive) ascending order of the key**. Each value is an array
  of `IdeLocal` (`[]` when empty). The dictionary itself is always written (`{}` when empty).
- Integer and boolean members of an object are always written; they have no "absent" state.

## 3. Entity key

`IdeKeys.EntityKey(e, occurrence)` = `ParentPath + "|" + Kind + "|" + Name + "|" + occurrence`, where a null part is the
empty string and `occurrence` is the decimal, 0-based position among entities in document order that share the same first
three parts. Example: `Outer/Inner|Method|Foo|1`; a global function: `|Function|F|0`.

## 4. Objects and properties

Types: `s` string (omitted if null or empty), `i` integer, `b` boolean, `[T]` list (always written), `T?` object (omitted if null).

### IdeFile (root object)

| JSON name | Type | Meaning |
|---|---|---|
| `path` | s | Source file path as given to the tool. |
| `dialect` | s | Dialect name (`Core`, `VO`, ...). |
| `crash` | s | Exception text if the parser crashed on this file; otherwise absent. |
| `entities` | [IdeEntity] | All entities in document order (types, members, functions, ...). |
| `blocks` | [IdeBlock] | Block structure (IF/ENDIF, ...) in document order. |
| `localsByEntity` | {string: [IdeLocal]} | Locals per entity, key = entity key (section 3), ordinal-sorted. |
| `unsupported` | [IdeUnsupported] | Source regions of constructs the new parser does not support. |

### IdeEntity

| JSON name | Type | Meaning |
|---|---|---|
| `kind` | s | Code model `Kind` member name (`Function`, `Class`, `Method`, ...). The FoxPro main program (statements in front of the first entity) is a `Function` named after the source file without its extension (`main` without a source path), type `USUAL`. |
| `name` | s | Entity name. |
| `parentPath` | s | `/`-joined names of the enclosing types; absent for global members (never written as `""`). |
| `namespace` | s | Enclosing namespace. |
| `modifiers` | [s] | Code model `Modifiers` flag names, sorted ordinally, aliases resolved to the first name (`Private`, not `Hidden`). |
| `typeName` | s | Return/field/property type. |
| `baseTypeName` | s | Base type (classes). |
| `interfaces` | [s] | Implemented interfaces. |
| `typeParameters` | [s] | Generic type parameter names. |
| `constraints` | [s] | Generic constraints. |
| `callingConvention` | s | Calling convention. |
| `isExtension` | b | Extension method. |
| `isPartial` | b | Partial type. |
| `classType` | s | Class type detail (e.g. structure/interface/...). |
| `subType` | s | Sub-type detail. |
| `value` | s | Value text (constants, enum members, defines). |
| `parameters` | [IdeParameter] | Parameters in order. |
| `customAttributes` | s | Attribute text. |
| `singleLine` | b | Entity occupies a single line. |
| `xmlComments` | s | XML documentation comment text. |
| `startOfXmlComments` | i | Character offset of the XML comment start. |
| `sourceCode` | s | Source text of the entity. |
| `blockTokens` | [IdeToken] | Block tokens inside the entity (each written as an IdeToken object). |
| `span` | IdeSpan? | Entity source span. |

### IdeParameter

| JSON name | Type | Meaning |
|---|---|---|
| `name` | s | Parameter name. |
| `typeName` | s | Type text. |
| `paramKind` | s | One of `As`, `Ref`, `Out`, `Params`, `In`. |
| `defaultValue` | s | Default value text. |
| `span` | IdeSpan? | Source span. |

### IdeBlock

| JSON name | Type | Meaning |
|---|---|---|
| `keyword` | s | `Kw1` or `Kw1 + " " + Kw2`, as `XTokenType` names. |
| `token` | IdeToken? | The opening token. |
| `children` | [IdeBlockChild] | Continuation tokens (ELSE, CASE, ...). |
| `closed` | b | The block has a closing token. |
| `canJump` | b | The block can be jumped to/from. |

### IdeBlockChild

| JSON name | Type | Meaning |
|---|---|---|
| `keyword` | s | `XTokenType` name of the child. |
| `token` | IdeToken? | The child token. |

### IdeLocal

| JSON name | Type | Meaning |
|---|---|---|
| `name` | s | Local name. |
| `typeName` | s | Type text. |
| `localKind` | s | One of `As`, `Is`, `Var`, `Undeclared`. |
| `isArray` | b | Declared as array. |
| `expression` | s | Initializer expression text. |
| `span` | IdeSpan? | Source span. |

### IdeUnsupported

| JSON name | Type | Meaning |
|---|---|---|
| `construct` | s | Name of the unsupported construct. |
| `start` | i | Start character offset. |
| `stop` | i | Inclusive end character offset. |

### IdeToken

| JSON name | Type | Meaning |
|---|---|---|
| `type` | s | `XSharpLexer` token name (`IF`, `ENDIF`). |
| `start` | i | Character offset. |
| `line` | i | 0-based line. |

### IdeSpan

| JSON name | Type | Meaning |
|---|---|---|
| `startLine` | i | 0-based. |
| `startColumn` | i | 0-based. |
| `endLine` | i | 0-based. |
| `endColumn` | i | 0-based. |
| `start` | i | Inclusive character offset, as `TextInterval`. |
| `stop` | i | Inclusive character offset. |

## 5. Reading

`IdeJson.Read` accepts any valid JSON with these property names (case-insensitive); omitted strings read as null (a `""` in the input reads as `""`) and
omitted lists as empty. Only the writer's output format is normative.

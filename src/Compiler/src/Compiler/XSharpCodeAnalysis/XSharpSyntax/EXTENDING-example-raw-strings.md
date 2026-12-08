# Worked example: raw string literals

A walk through `EXTENDING.md` for one concrete feature: what changes where, with the code. This is a **sketch**, not a
finished design: the prefix and the exact rules are proposals, the code fragments show the shape of each change against
the code as of 2026-11-20 (line numbers drift).

## What X# already has (so: what is really new)

Read `XSharpLexerCode.parseString` before designing anything — plain strings are closer to "raw" than one might think:

| Today | Behaviour |
|---|---|
| `"..."` | no backslash escapes (`"C:\temp\new"` is literally that); a doubled quote is one quote: `"say ""hi"""` → `say "hi"` (the lexer's `eat2` branch); ends at the line end (else `INCOMPLETE_STRING_CONST`) |
| `'...'` | the same with `'` (dialects with single-quoted strings) |
| `e"..."` | backslash escapes (`\n`, `\"`, ...) |
| `i"..."`, `ie"..."` / `ei"..."` | interpolated, without / with escapes |
| `[...]` | bracketed string (VO, where the lexer decides it is a string) |
| `TEXT TO var ... ENDTEXT` | a multi-line text block (statement, `TEXT_STRING_CONST` lines) |

So "`""` as an escape for `"`" and "no backslash escapes" are **not** new. What a raw string literal would add:

1. **It may span lines** — the only thing no string literal can do today.
2. Optionally later: strip the common indentation of the lines (as C# raw strings do); left out here.

## Proposal

- **Prefix `r`** (also `R`), in line with `e`, `i`, `c`: `r"..."`.
  - `@"..."` (C# verbatim) collides with `@` (address-of in VO, `@@` escaped identifiers).
  - `"""..."""` (C# 11) collides with the doubled-quote rule: `"""a"` is a valid string today (`"a`).
  - Conflict check: `r` directly followed by `"` outside a string occurs nowhere in the repository sources or the two
    external code bases (all hits of a search are inside existing strings). It is still a lexing change for that sequence,
    as `e"`/`i"`/`c"` were.
- **Rules**: the text between `r"` and the closing `"` as it is in the file, line breaks included (the file's own line
  ends); `""` is one `"`; no backslash escapes; the literal ends at a `"` not followed by `"`; end of file before that →
  `INCOMPLETE_STRING_CONST` with an error. Not combined with `i`/`e` in this step (`ri"` would be a follow-up).
- **Every dialect** (it is lexing only); the FoxPro `;` line-continuation rule inside strings does not apply inside a raw
  string.

```xsharp
LOCAL cSql := r"
    SELECT Name, ""Order""
      FROM Customer
     WHERE City = 'Bozen'
" AS STRING
LOCAL cPath := r"C:\temp\new"          // the same as "C:\temp\new" today
```

## 1. Compiler: lexer, grammar, value

### 1.1 Token type — `Parser/XSharpLexer.g4`

```antlr
SYMBOL_CONST,CHAR_CONST,STRING_CONST,ESCAPED_STRING_CONST,INTERPOLATED_STRING_CONST,INCOMPLETE_STRING_CONST,TEXT_STRING_CONST,BRACKETED_STRING_CONST,
RAW_STRING_CONST,
```

Inserted inside the constants group, so that `FIRST_CONSTANT < RAW_STRING_CONST < LAST_CONSTANT` and every "is it a
literal" range check (`XSharpLexer.IsConstant`, the preprocessor's literal markers) covers it without further changes.
Consequence: every token type after it moves up by one (`RAW_STRING_CONST` = 326, `LAST_CONSTANT` 328, ..., `EOS` 362,
`LAST` 364). All code uses the symbolic names, but the generated ANTLR files (`Generated/XSharp*.tokens`, lexer and parser)
must be regenerated, and the new parser's `XsSyntaxKind` must follow (step 2.1).

### 1.2 Recognize `r"` — `Parser/XSharpLexerCode.cs`, the letter dispatch (next to `e`/`i`/`c`, ~line 1400)

```csharp
case 'r':
case 'R':
    if (La(2) == '"')               // raw string
        goto case '"';
    goto case 'a';
```

### 1.3 Lex the literal — `parseString` (~line 792)

```csharp
bool raw = false;
...
else if (ExpectAny('R', 'r'))
{
    parseOne(RAW_STRING_CONST);
    raw = true;
}
else
{
    if (ExpectAny('E', 'e')) ...
```

and in the loop:

```csharp
case EOF:
case 10:        // \n
case 13:        // \r
    if (raw && La(1) != EOF)
        goto default;           // a raw string spans lines; line/column bookkeeping as for ML_COMMENT
    eos = true;
    parseType(INCOMPLETE_STRING_CONST);
    break;
case ';':
    if (Dialect != XSharpDialect.FoxPro || raw)
        goto default;
```

The `default` branch already handles `""` (one quote, `eat2`) and the end quote; `allow_esc` stays false. Check that the
line counter of the lexer advances over the line breaks inside the token (the multi-line comment code is the model), so
that tokens after the literal keep correct line numbers in diagnostics and the debugger.

### 1.4 Grammar — `Parser/XSharp.g4`

```antlr
literalValue        : Token=
                    ( TRUE_CONST
                    ...
                    | BRACKETED_STRING_CONST
                    | RAW_STRING_CONST
```

Plus any other rule that lists the string token types explicitly (search the grammar for `BRACKETED_STRING_CONST`).

### 1.5 Value — `Parser/XSharpTokenExtensions.cs`

The lexer has already collapsed `""` to `"` in the token text (the `eat2` branch consumes the second quote without adding
it), so the value is the text without `r"` and the closing quote:

```csharp
case XSharpParser.RAW_STRING_CONST:
    r = SyntaxFactory.Literal(SyntaxFactory.WS, text, RawStringValue(text), SyntaxFactory.WS);
    break;
...
private static string RawStringValue(string text)
    => text.Length > 3 ? text.Substring(2, text.Length - 3) : "";
```

Add the type to the other switches of the file that list the string types (the value switch near the top, the
"is a string" list further down). Roslyn itself needs nothing: the transformation hands it a string literal.

### 1.6 What follows automatically, and what to check

- `XSharp.VSParser` compiles the same lexer sources: the old IDE path gets the token for free.
- Preprocessor (`Preprocessor/XSharpPreprocessor.cs`, `XSharpPPTokenExtensions.cs`): string tokens in `#command` /
  `#translate` matching and result markers (`<"x">`) — check they treat the new type like `STRING_CONST`.
- Macro compiler (`src/Runtime/MacroCompiler/Syntax/Lexer.cs`) has its own lexer: only if raw strings should work in
  macros; otherwise document that they do not.
- Compiler tests: a new `src/CompilerTests` case with single-line and multi-line raw strings, `""` inside, backslashes,
  text that looks like code (`FUNCTION X`, `// comment`, `&&`, `;` at a line end), an unterminated one (error), and each
  dialect.

## 2. New parser (`XSharp.Syntax`)

### 2.1 Kinds — `XSharpSyntax/XsSyntaxKind.cs`

```csharp
BRACKETED_STRING_CONST = 325,
RAW_STRING_CONST = 326,
// every token kind after it +1 (LAST_CONSTANT = 328, ..., NL = 361, EOS = 362, UNRECOGNIZED = 363, LAST = 364)
```

The unit test that compares `XsSyntaxKind` with `XSharp.tokens` fails until both agree. Trivia (900+) and node kinds
(1000+) do not move.

### 2.2 Native lexer — `InternalSyntax/NativeLexer/XsNativeLexer.cs`

The same two changes as in 1.2 and 1.3: a `case 'r': case 'R': if (La(2) == '"') ParseString(); else ParseId();` in the
dispatch (~line 1050) and the `raw` flag in `ParseString` (~line 478), including the FoxPro `;` case (`case ';' when
_dialect == XSharpDialect.FoxPro && !raw`). Then the parity runs must stay at 0 differences: `LexParityTests`,
`XSharpSyntax.Bench --token-parity`, `--lex-parity` over the repository corpus and the external bases.

### 2.3 Parser

Nothing: `XsLanguageParser.IsLiteral` (`XsLanguageParser.cs`) takes every kind between `FIRST_CONSTANT` and
`LAST_CONSTANT`, as `XSharpLexer.IsConstant` does on the compiler side — that is why 1.1 puts the type inside that range.
No new node: the literal stays a literal expression with a token.

### 2.4 Incremental reparse — `InternalSyntax/XsIncrementalParser.cs`

The one real risk of the feature. The incremental parser re-lexes only the edited member and requires that "a block
comment or line continuation must not cross" the range end (~line 673). A raw string is the third token that can cross
lines: typing `r"` (or deleting its closing quote) turns the rest of the file into string text. Extend that check to
`RAW_STRING_CONST` (and to an `INCOMPLETE_STRING_CONST` that started as `r"`), so such an edit falls back to a full parse.
Tests in `IncrementalTests`: open a raw string in a member, close it, edit inside a multi-line one, type `r` in front of
an existing string — each `..._EqualsFull`.

### 2.5 Recovery and boundaries

Member-boundary detection works on tokens, so `FUNCTION X` inside a raw string is string text, not a member start —
cover it with a test (`ParserMemberBoundaryTests`) anyway, including the unterminated case (the rest of the file is one
incomplete string; the parser must report it once and not loop).

## 3. IDE (`src/VisualStudio`, `XSharpSyntax.Ide`)

Multi-line tokens exist already (`ML_COMMENT`, `TEXT_STRING_CONST` lines); follow how they are handled:

| Where | What |
|---|---|
| `LanguageService/Colorizer/ColorCore.cs` | string color for the token, and for its continuation lines the per-line state as for `ML_COMMENT` (`LineFlags`) so that a line in the middle of a raw string is colored as string after an edit |
| `XSharpSyntax.Ide/IdeTokenView.cs`, `LanguageService/Colorizer/TreeTokenSource.cs` | the per-line pieces of a token that spans lines (today: block comments, text blocks) |
| `LanguageService/Formatting/LineFormatter.cs` | never re-indent a line inside a raw string (as for `ML_COMMENT`) — it would change the string's value |
| `FindReferences/ReferenceCandidateScanner.cs`, `ReferenceLineText.cs`, `OverloadFilter.cs` | the type counts as `Strings` (names inside it are text, not references) |
| `Lookup/XSharpLookup.cs` | the type of the literal is `STRING` (next to `TEXT_STRING_CONST`) |
| old code model parser (`XSharpCodeModelXs/Parser/XsParser.prg`) | only the option-off path; check that its statement and block detection does not take a line inside the string as a statement |

## 4. Diff tool and gates

No new entity, block or local, so the diff tool's comparison does not change. Run the gates anyway (repo corpus,
fixtures, external bases): a lexing change that moved token numbers is exactly what the oracle and the token parity
catch. Add a small fixture file with raw strings to an in-scope corpus so that the oracle compares ANTLR and the new
parser on it.

## 5. Order of work

1. Compiler: 1.1 → 1.5, regenerate ANTLR, compiler tests (the feature exists from here on).
2. New parser: 2.1, 2.2 (parity 0), 2.3, 2.4, 2.5 with tests; `XSharpSyntax.Tests` green.
3. IDE: section 3, with a manual check in the Exp instance (typing `r"`, a multi-line raw string, formatting a document
   with one).
4. Gates; help documentation (`docs/Help`, literals).

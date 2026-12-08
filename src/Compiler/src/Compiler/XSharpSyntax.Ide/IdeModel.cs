using System.Collections.Generic;

namespace XSharp.Syntax.Ide
{
    // Neutral outline model; see ide-schema.md for the JSON contract. Property declaration order is the JSON order.

    /// <summary>0-based line/column; Start/Stop are inclusive character offsets, as TextInterval.</summary>
    public sealed class IdeSpan
    {
        public int StartLine { get; set; }
        public int StartColumn { get; set; }
        public int EndLine { get; set; }
        public int EndColumn { get; set; }
        public int Start { get; set; }
        public int Stop { get; set; }
    }

    public sealed class IdeToken
    {
        /// <summary>XSharpLexer token name, e.g. "IF", "ENDIF".</summary>
        public string Type { get; set; }
        public int Start { get; set; }
        /// <summary>0-based.</summary>
        public int Line { get; set; }
    }

    public sealed class IdeParameter
    {
        public string Name { get; set; }
        public string TypeName { get; set; }
        /// <summary>As, Ref, Out, Params or In.</summary>
        public string ParamKind { get; set; }
        public string DefaultValue { get; set; }
        public IdeSpan Span { get; set; }
    }

    public sealed class IdeEntity
    {
        public string Kind { get; set; }
        public string Name { get; set; }
        public string ParentPath { get; set; }
        public string Namespace { get; set; }
        public List<string> Modifiers { get; set; } = new List<string>();
        public string TypeName { get; set; }
        public string BaseTypeName { get; set; }
        public List<string> Interfaces { get; set; } = new List<string>();
        public List<string> TypeParameters { get; set; } = new List<string>();
        public List<string> Constraints { get; set; } = new List<string>();
        public string CallingConvention { get; set; }
        public bool IsExtension { get; set; }
        public bool IsPartial { get; set; }
        public string ClassType { get; set; }
        public string SubType { get; set; }
        public string Value { get; set; }
        public List<IdeParameter> Parameters { get; set; } = new List<IdeParameter>();
        public string CustomAttributes { get; set; }
        public bool SingleLine { get; set; }
        public string XmlComments { get; set; }
        public int StartOfXmlComments { get; set; }
        public string SourceCode { get; set; }
        public List<IdeToken> BlockTokens { get; set; } = new List<IdeToken>();
        public IdeSpan Span { get; set; }

        /// <summary>
        /// For a Delegate: its Invoke member, which carries the signature (XsParser adds it to the delegate type, outside the
        /// entity list; the VS code model needs it). Not part of the JSON contract (ide-schema.md): IdeJson does not write it.
        /// </summary>
        public IdeEntity Invoke { get; set; }

        /// <summary>
        /// For a Class or Structure with primary-constructor parameters: the constructor member XsParser adds to the type, outside
        /// the entity list (XsParser.ParseTypeDef). Not part of the JSON contract either.
        /// </summary>
        public IdeEntity PrimaryConstructor { get; set; }
    }

    public sealed class IdeBlockChild
    {
        public string Keyword { get; set; }
        public IdeToken Token { get; set; }
    }

    public sealed class IdeBlock
    {
        /// <summary>Kw1, or Kw1 + " " + Kw2, as XTokenType names.</summary>
        public string Keyword { get; set; }
        public IdeToken Token { get; set; }
        public List<IdeBlockChild> Children { get; set; } = new List<IdeBlockChild>();
        public bool Closed { get; set; }
        public bool CanJump { get; set; }
    }

    public sealed class IdeLocal
    {
        public string Name { get; set; }
        public string TypeName { get; set; }
        /// <summary>As, Is, Var or Undeclared.</summary>
        public string LocalKind { get; set; }
        public bool IsArray { get; set; }
        public string Expression { get; set; }
        public IdeSpan Span { get; set; }

        /// <summary>
        /// For a Var local: XsParser's ImpliedKind name (Assignment, InCollection, LoopCounter, Using, TypeCheck, OutParam), which
        /// the language service's type lookup of an implied local switches on; null otherwise. Not part of the JSON contract
        /// (ide-schema.md): IdeJson does not write it.
        /// </summary>
        public string ImpliedKind { get; set; }
    }

    public sealed class IdeUnsupported
    {
        public string Construct { get; set; }
        public int Start { get; set; }
        public int Stop { get; set; }
    }

    /// <summary>
    /// One opaque UDC line of the new parser (XsIdeAdapter.Build with command lines). Not part of
    /// <see cref="IdeFile"/> and of the JSON contract: the runner's "command lines" table only.
    /// </summary>
    public sealed class IdeCommandLine
    {
        /// <summary>The rule word that accounts for the line (upper case), or the first token of an unknown command.</summary>
        public string Word { get; set; }
        /// <summary>0-based line of the statement's first token.</summary>
        public int Line { get; set; }
        /// <summary>0-based line of the statement's last token (the lines of a ';'-continued statement).</summary>
        public int EndLine { get; set; }
        /// <summary>A rule word accounts for the line (no diagnostic); false: an unknown command (Unsupported).</summary>
        public bool Known { get; set; }
        /// <summary>The tree's UDC oracle claimed the statement (a #command-type rule starts at its first token), as opposed to a re-read statement.</summary>
        public bool Claimed { get; set; }
    }

    public sealed class IdeFile
    {
        public string Path { get; set; }
        public string Dialect { get; set; }
        public string Crash { get; set; }
        public List<IdeEntity> Entities { get; set; } = new List<IdeEntity>();
        public List<IdeBlock> Blocks { get; set; } = new List<IdeBlock>();
        /// <summary>Keyed by IdeKeys.EntityKey.</summary>
        public Dictionary<string, List<IdeLocal>> LocalsByEntity { get; set; } = new Dictionary<string, List<IdeLocal>>();
        public List<IdeUnsupported> Unsupported { get; set; } = new List<IdeUnsupported>();
    }

    public static class IdeKeys
    {
        /// <summary>ParentPath|Kind|Name|occurrence; occurrence is 0-based in document order among entities with the same first three parts.</summary>
        public static string EntityKey(IdeEntity e, int occurrence)
        {
            return (e.ParentPath ?? "") + "|" + (e.Kind ?? "") + "|" + (e.Name ?? "") + "|" + occurrence.ToString(System.Globalization.CultureInfo.InvariantCulture);
        }
    }
}

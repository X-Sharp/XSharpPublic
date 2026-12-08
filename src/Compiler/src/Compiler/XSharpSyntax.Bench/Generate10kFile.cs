//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Collections.Generic;
using System.Globalization;
using System.Text;

namespace XSharp.Syntax.Bench
{
    /// <summary>A generated benchmark file and the positions where a typing edit may happen.</summary>
    public sealed class GeneratedFile
    {
        public GeneratedFile(string name, string text, int lines, IReadOnlyList<(int Start, int Length)> bodyLines)
        {
            Name = name;
            Text = text;
            Lines = lines;
            BodyLines = bodyLines;
        }

        public string Name { get; }

        /// <summary>The Core-dialect source, CRLF line ends.</summary>
        public string Text { get; }

        public int Lines { get; }

        /// <summary>The statement lines inside method, constructor and property bodies: offset of the first non-blank character and length up to the line end.</summary>
        public IReadOnlyList<(int Start, int Length)> BodyLines { get; }
    }

    /// <summary>
    /// Deterministic 10,000-line Core files for the incremental reparse benchmark, made from a 50-line class
    /// template whose identifiers get a per-copy suffix.
    /// <list type="bullet">
    /// <item><see cref="Plan"/>: 200 copies of the class (the plan's file).</item>
    /// <item><see cref="SingleClass"/>: one CLASS ... END CLASS with the member section of the template repeated 208 times
    /// (renamed), plus 14 comment lines: the typical shape of a Core file with one big class.</item>
    /// </list>
    /// </summary>
    public static class Generate10kFile
    {
        public const int TemplateLines = 50;

        public const int PlanCopies = 200;

        public const int SingleClassCopies = 208;

        public const int TargetLines = 10000;

        private const string Header = "CLASS Customer{0} INHERIT BaseEntity";

        private const string Footer = "END CLASS";

        /// <summary>The 48 member lines of the template. A leading '*' marks a body line (a typing position).</summary>
        private static readonly string[] s_members =
        {
            "    PRIVATE _name{0} AS STRING",
            "    PRIVATE _count{0} AS INT",
            "    PRIVATE _total{0} AS REAL8",
            "",
            "    CONSTRUCTOR(name AS STRING)",
            "*        SELF:_name{0} := name",
            "*        SELF:_count{0} := 0",
            "*        SELF:_total{0} := 0.0",
            "*        RETURN",
            "",
            "    PROPERTY Name{0} AS STRING GET _name{0}",
            "",
            "    METHOD Add{0}(amount AS REAL8) AS VOID",
            "*        IF amount <= 0",
            "*            RETURN",
            "*        ENDIF",
            "*        SELF:_count{0} += 1",
            "*        SELF:_total{0} += amount",
            "*        RETURN",
            "",
            "    METHOD Average{0}() AS REAL8",
            "*        LOCAL result AS REAL8",
            "*        IF SELF:_count{0} == 0",
            "*            result := 0.0",
            "*        ELSE",
            "*            result := SELF:_total{0} / SELF:_count{0}",
            "*        ENDIF",
            "*        RETURN result",
            "",
            "    METHOD Describe{0}(prefix AS STRING) AS STRING",
            "*        LOCAL desc := prefix + \": \" AS STRING",
            "*        LOCAL i AS INT",
            "*        FOR i := 1 TO SELF:_count{0}",
            "*            desc += i:ToString() + \" \"",
            "*        NEXT",
            "*        DO WHILE desc:Length > 80",
            "*            desc := desc:Substring(0, 80)",
            "*        ENDDO",
            "*        RETURN desc + SELF:_name{0}",
            "",
            "    METHOD Reset{0}() AS VOID",
            "*        // reset the counters of Customer{0}",
            "*        SELF:_count{0} := 0",
            "*        SELF:_total{0} := 0.0",
            "*        Console.WriteLine(\"Reset \" + SELF:_name{0})",
            "*        RETURN",
            "",
            "    PROPERTY Count{0} AS INT GET _count{0}",
        };

        /// <summary>The plan's file: 200 copies of the 50-line class, 10,000 lines.</summary>
        public static GeneratedFile Plan(int copies = PlanCopies)
        {
            var writer = new Writer();
            for (int copy = 1; copy <= copies; copy++)
            {
                var suffix = copy.ToString("D3", CultureInfo.InvariantCulture);
                writer.Line(string.Format(CultureInfo.InvariantCulture, Header, suffix));
                writer.Members(suffix);
                writer.Line(Footer);
            }
            return writer.Build("plan-200-classes");
        }

        /// <summary>One class with 208 renamed copies of the member section and 14 comment lines: 10,000 lines.</summary>
        public static GeneratedFile SingleClass(int copies = SingleClassCopies)
        {
            var writer = new Writer();
            writer.Line("CLASS BigCustomer INHERIT BaseEntity");
            for (int copy = 1; copy <= copies; copy++)
            {
                writer.Members(copy.ToString("D3", CultureInfo.InvariantCulture));
            }
            // pad to exactly 10,000 lines when the default size is generated
            int padding = copies == SingleClassCopies ? TargetLines - 2 - copies * s_members.Length : 0;
            for (int i = 1; i <= padding; i++)
            {
                writer.Line("    // padding " + i.ToString(CultureInfo.InvariantCulture));
            }
            writer.Line(Footer);
            return writer.Build("single-class");
        }

        private sealed class Writer
        {
            private readonly StringBuilder _sb = new StringBuilder(400 * 1024);
            private readonly List<(int Start, int Length)> _body = new List<(int Start, int Length)>();
            private int _lines;

            public void Line(string line, bool body = false)
            {
                if (body)
                {
                    int indent = 0;
                    while (indent < line.Length && line[indent] == ' ')
                    {
                        indent++;
                    }
                    _body.Add((_sb.Length + indent, line.Length - indent));
                }
                _sb.Append(line).Append("\r\n");
                _lines++;
            }

            public void Members(string suffix)
            {
                foreach (var member in s_members)
                {
                    bool body = member.StartsWith("*", StringComparison.Ordinal);
                    var line = body ? member.Substring(1) : member;
                    Line(string.Format(CultureInfo.InvariantCulture, line, suffix), body);
                }
            }

            public GeneratedFile Build(string name) => new GeneratedFile(name, _sb.ToString(), _lines, _body);
        }

        static Generate10kFile()
        {
            if (s_members.Length + 2 != TemplateLines)
            {
                throw new InvalidOperationException("the class template must have " + TemplateLines + " lines");
            }
        }
    }
}

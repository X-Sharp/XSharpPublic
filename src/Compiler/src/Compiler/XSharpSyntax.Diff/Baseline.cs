//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Collections.Generic;
using System.Globalization;
using System.IO;
using System.Security.Cryptography;
using System.Text;

namespace XSharp.Syntax.Diff
{
    /// <summary>
    /// One Mismatch diff as stored in baseline.tsv (an "M" line), or a frozen allowlisted diff (an "A" line, same fields).
    /// Field/Old/New are null where the file has "-".
    /// </summary>
    public sealed class BaselineMismatch
    {
        public string Path { get; set; }
        public IdeArea Area { get; set; }
        public DiffRule Rule { get; set; }
        public string Key { get; set; }
        public string Field { get; set; }
        public string Old { get; set; }
        public string New { get; set; }

        /// <summary>The baseline entry of a run diff (Path uses '/' separators).</summary>
        public static BaselineMismatch From(IdeDiff d)
        {
            return new BaselineMismatch
            {
                Path = d.File == null ? null : d.File.Replace('\\', '/'),
                Area = d.Area,
                Rule = d.Rule,
                Key = d.Key,
                Field = d.Field,
                Old = d.Old,
                New = d.New
            };
        }

        /// <summary>Path|Area|Rule|Key|Field; Old and New are not part of the identity.</summary>
        public string Identity
        {
            get { return Path + "|" + Area + "|" + Rule + "|" + Key + "|" + Field; }
        }
    }

    /// <summary>
    /// The key-set baseline (baseline.tsv): file hashes (F), accepted mismatches (M), frozen allowlisted diffs (A) and
    /// unsupported-construct counts (U).
    /// </summary>
    public sealed class Baseline
    {
        public const string Header = "# xsharp-syntax-diff baseline v1";

        public Dictionary<string, string> FileHashes { get; set; } = new Dictionary<string, string>(StringComparer.Ordinal);
        public List<BaselineMismatch> Mismatches { get; set; } = new List<BaselineMismatch>();
        /// <summary>Frozen allowlisted diffs ("A" lines): diffs allowlisted by an entry with "when", same fields as an M line.</summary>
        public List<BaselineMismatch> Allowlisted { get; set; } = new List<BaselineMismatch>();
        public Dictionary<(string Path, string Construct), int> Unsupported { get; set; } = new Dictionary<(string Path, string Construct), int>();
        /// <summary>Oracle C1 verdict disagreements ("V" lines): path to the ANTLR and new-parser syntax verdicts, each "ok" or "error".</summary>
        public Dictionary<string, (string Antlr, string New)> Verdicts { get; set; } = new Dictionary<string, (string Antlr, string New)>(StringComparer.Ordinal);

        /// <summary>The syntax verdicts of a V line and of the oracle allowlist.</summary>
        public const string VerdictOk = "ok";
        public const string VerdictError = "error";

        public static Baseline Load(string path)
        {
            var text = File.ReadAllText(path, Encoding.UTF8);
            var lines = text.Split('\n');
            var result = new Baseline();
            if (lines.Length == 0 || TrimCr(lines[0]) != Header)
                throw new InvalidDataException("Baseline '" + path + "' line 1: expected header '" + Header + "'.");
            for (int i = 1; i < lines.Length; i++)
            {
                var line = TrimCr(lines[i]);
                if (line.Length == 0 || line[0] == '#')
                    continue;
                int lineNo = i + 1;
                var f = line.Split('\t');
                switch (f[0])
                {
                    case "F":
                    {
                        RequireCount(path, lineNo, f, 3);
                        var file = Required(f[1], "path", path, lineNo);
                        if (result.FileHashes.ContainsKey(file))
                            throw new InvalidDataException("Baseline '" + path + "' line " + lineNo + ": duplicate F line for '" + file + "'.");
                        result.FileHashes[file] = Unescape(f[2], lineNo);
                        break;
                    }
                    case "M":
                        result.Mismatches.Add(ParseEntry(f, path, lineNo));
                        break;
                    case "A":
                        result.Allowlisted.Add(ParseEntry(f, path, lineNo));
                        break;
                    case "U":
                    {
                        RequireCount(path, lineNo, f, 4);
                        var key = (Required(f[1], "path", path, lineNo), Required(f[2], "construct", path, lineNo));
                        int count;
                        if (!int.TryParse(f[3], NumberStyles.None, CultureInfo.InvariantCulture, out count))
                            throw new InvalidDataException("Baseline '" + path + "' line " + lineNo + ": invalid count '" + f[3] + "'.");
                        if (result.Unsupported.ContainsKey(key))
                            throw new InvalidDataException("Baseline '" + path + "' line " + lineNo + ": duplicate U line for '" + key.Item1 + "', '" + key.Item2 + "'.");
                        result.Unsupported[key] = count;
                        break;
                    }
                    case "V":
                    {
                        RequireCount(path, lineNo, f, 4);
                        var file = Required(f[1], "path", path, lineNo);
                        var antlr = Verdict(f[2], "antlr verdict", path, lineNo);
                        var neu = Verdict(f[3], "new verdict", path, lineNo);
                        if (result.Verdicts.ContainsKey(file))
                            throw new InvalidDataException("Baseline '" + path + "' line " + lineNo + ": duplicate V line for '" + file + "'.");
                        result.Verdicts[file] = (antlr, neu);
                        break;
                    }
                    default:
                        throw new InvalidDataException("Baseline '" + path + "' line " + lineNo + ": unknown line type '" + f[0] + "'.");
                }
            }
            return result;
        }

        public void Save(string path)
        {
            var lines = new List<string>();
            foreach (var kv in FileHashes)
                lines.Add("F\t" + Escape(kv.Key) + "\t" + Escape(kv.Value));
            foreach (var m in Mismatches)
                lines.Add(EntryLine("M", m));
            foreach (var m in Allowlisted)
                lines.Add(EntryLine("A", m));
            foreach (var kv in Unsupported)
                lines.Add("U\t" + Escape(kv.Key.Path) + "\t" + Escape(kv.Key.Construct) + "\t" + kv.Value.ToString(CultureInfo.InvariantCulture));
            foreach (var kv in Verdicts)
                lines.Add("V\t" + Escape(kv.Key) + "\t" + Escape(kv.Value.Antlr) + "\t" + Escape(kv.Value.New));
            lines.Sort(StringComparer.Ordinal);
            var sb = new StringBuilder();
            sb.Append(Header).Append('\n');
            foreach (var l in lines)
                sb.Append(l).Append('\n');
            File.WriteAllText(path, sb.ToString(), new UTF8Encoding(false));
        }

        /// <summary>Lower-case hex SHA-256 of the UTF-8 bytes of <paramref name="text"/>.</summary>
        public static string HashText(string text)
        {
            var hash = SHA256.HashData(Encoding.UTF8.GetBytes(text));
            return Convert.ToHexString(hash).ToLowerInvariant();
        }

        /// <summary>Hash of the file's text (BOM stripped) with line ends normalized to LF.</summary>
        public static string HashFile(string absolutePath)
        {
            var text = File.ReadAllText(absolutePath, Encoding.UTF8);
            return HashText(text.Replace("\r\n", "\n").Replace('\r', '\n'));
        }

        /// <summary>An M or A line: type, path, area, rule, key, field, old, new.</summary>
        private static string EntryLine(string type, BaselineMismatch m)
        {
            return type + "\t" + Escape(m.Path) + "\t" + Escape(m.Area.ToString()) + "\t" + Escape(m.Rule.ToString()) + "\t" +
                   Escape(m.Key) + "\t" + Escape(m.Field) + "\t" + Escape(m.Old) + "\t" + Escape(m.New);
        }

        /// <summary>The fields of an M or A line.</summary>
        private static BaselineMismatch ParseEntry(string[] f, string path, int lineNo)
        {
            RequireCount(path, lineNo, f, 8);
            return new BaselineMismatch
            {
                Path = Required(f[1], "path", path, lineNo),
                Area = ParseEnum<IdeArea>(Unescape(f[2], lineNo), "area", path, lineNo),
                Rule = ParseEnum<DiffRule>(Unescape(f[3], lineNo), "rule", path, lineNo),
                Key = Unescape(f[4], lineNo),
                Field = Unescape(f[5], lineNo),
                Old = Unescape(f[6], lineNo),
                New = Unescape(f[7], lineNo)
            };
        }

        /// <summary>The unescaped field; "-" (null) or empty is an error.</summary>
        private static string Required(string field, string what, string path, int lineNo)
        {
            var value = Unescape(field, lineNo);
            if (string.IsNullOrEmpty(value))
                throw new InvalidDataException("Baseline '" + path + "' line " + lineNo + ": the " + what + " is missing ('" + field + "').");
            return value;
        }

        /// <summary>The field of a V line: exactly "ok" or "error".</summary>
        private static string Verdict(string field, string what, string path, int lineNo)
        {
            if (field != VerdictOk && field != VerdictError)
                throw new InvalidDataException("Baseline '" + path + "' line " + lineNo + ": invalid " + what + " '" + field + "' (expected '" + VerdictOk + "' or '" + VerdictError + "').");
            return field;
        }

        private static string TrimCr(string s)
        {
            return s.Length > 0 && s[s.Length - 1] == '\r' ? s.Substring(0, s.Length - 1) : s;
        }

        private static void RequireCount(string path, int lineNo, string[] fields, int expected)
        {
            if (fields.Length != expected)
                throw new InvalidDataException("Baseline '" + path + "' line " + lineNo + ": expected " + expected +
                                               " fields for a '" + fields[0] + "' line, found " + fields.Length + ".");
        }

        private static T ParseEnum<T>(string name, string what, string path, int lineNo) where T : struct
        {
            if (name == null || Array.IndexOf(Enum.GetNames(typeof(T)), name) < 0)
                throw new InvalidDataException("Baseline '" + path + "' line " + lineNo + ": unknown " + what + " '" + name + "'.");
            return Enum.Parse<T>(name);
        }

        private static string Escape(string value)
        {
            if (value == null)
                return "-";
            if (value == "-")
                return "\\-";
            if (value.IndexOfAny(new[] { '\\', '\t', '\r', '\n' }) < 0)
                return value;
            var sb = new StringBuilder(value.Length + 8);
            foreach (var c in value)
            {
                switch (c)
                {
                    case '\\': sb.Append("\\\\"); break;
                    case '\t': sb.Append("\\t"); break;
                    case '\r': sb.Append("\\r"); break;
                    case '\n': sb.Append("\\n"); break;
                    default: sb.Append(c); break;
                }
            }
            return sb.ToString();
        }

        private static string Unescape(string field, int lineNo)
        {
            if (field == "-")
                return null;
            if (field.IndexOf('\\') < 0)
                return field;
            var sb = new StringBuilder(field.Length);
            for (int i = 0; i < field.Length; i++)
            {
                var c = field[i];
                if (c != '\\')
                {
                    sb.Append(c);
                    continue;
                }
                if (++i >= field.Length)
                    throw new InvalidDataException("Baseline line " + lineNo + ": dangling escape in '" + field + "'.");
                switch (field[i])
                {
                    case '\\': sb.Append('\\'); break;
                    case 't': sb.Append('\t'); break;
                    case 'r': sb.Append('\r'); break;
                    case 'n': sb.Append('\n'); break;
                    case '-': sb.Append('-'); break;
                    default:
                        throw new InvalidDataException("Baseline line " + lineNo + ": unknown escape '\\" + field[i] + "' in '" + field + "'.");
                }
            }
            return sb.ToString();
        }
    }
}
